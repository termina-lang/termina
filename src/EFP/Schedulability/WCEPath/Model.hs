{-# LANGUAGE OverloadedStrings #-}

-- | The file of the paths of a module, <module>.twcep.json, with the paths, names and hash of each member.
module EFP.Schedulability.WCEPath.Model (
    MemberPaths(..),
    PathsFile,
    memberHashes,
    pathsFileName,
    readPathsFile,
    modulePaths,
    projectPaths,
    pathsMap,
    renderPathsFile
) where

import Control.Monad (forM, unless)
import Data.Aeson (FromJSON(..), Value(..), eitherDecode, object, toJSON, withObject, (.:), (.=))
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BL
import Data.Function (on)
import Data.List (find, groupBy)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesFileExist)
import System.FilePath ((</>), (<.>))

import EFP.Schedulability.WCEPath.AST
import EFP.Schedulability.WCEPath.Generator (genTransactionalWCEPS)
import EFP.Schedulability.WCEPath.Types
import Lowering.AST (AnnotatedProgram)
import Metrics.Coupling (Target(..), UnitKey, unitCalls)
import Semantic.Types (SemanticAnn)
import Utils.Annotations (QualifiedName)
import Utils.Hash (sha256Hex)

-- | The paths of a member and the hash of its code
data MemberPaths = MemberPaths {
    memberClass :: Identifier,
    memberName :: Identifier,
    memberHash :: String,
    memberPaths :: [WCEPath WCEPSemAnn]
  }

-- | The names and the blocks of the paths of each member in a file of paths
newtype PathsFile = PathsFile (M.Map (Identifier, Identifier) [(Identifier, Value)])

instance FromJSON PathsFile where
    parseJSON = withObject "paths" $ \o -> do
        format <- o .: "format"
        unless (format == (1 :: Int)) (fail ("unsupported format " ++ show format))
        members <- o .: "members"
        PathsFile . M.fromList <$> mapM member members

        where

            member = withObject "member" $ \m -> do
                cls <- m .: "class"
                name <- m .: "member"
                paths <- m .: "paths"
                namedPaths <- mapM (withObject "path" (\p -> (,) <$> p .: "name" <*> p .: "blocks")) paths
                return ((cls, name), namedPaths)

-- | The SHA-256 of each member and of the functions it calls, on their trees without annotations.
memberHashes :: [AnnotatedProgram a] -> M.Map (Identifier, Identifier) String
memberHashes programs =
    M.fromList [ ((cls, member), hashOf key) | key@(Just cls, member) <- M.keys texts ]

    where

        texts = unitTexts programs
        calls = unitCalls Nothing programs

        reach seen [] = seen
        reach seen (key : rest)
            | S.member key seen = reach seen rest
            | otherwise = reach (S.insert key seen) (functionsCalled key ++ rest)

        functionsCalled key = [ (Nothing, f) | UnitTarget Nothing f <- maybe [] M.keys (M.lookup key calls) ]

        hashOf key = "sha256:" ++ sha256Hex (BL.fromStrict (TE.encodeUtf8 (T.pack
            (unlines [ text | k <- S.toAscList (reach S.empty [key]), Just text <- [M.lookup k texts] ]))))

-- | The text of the tree of each function and of each member of a class
unitTexts :: [AnnotatedProgram a] -> M.Map UnitKey String
unitTexts = M.fromList . concatMap topLevel . concat

    where

        topLevel el =
            case el of
                Function name _ _ _ _ _ -> [((Nothing, identName name), show (fmap (const ()) el))]
                TypeDefinition (Class _ cls members _ _) _ ->
                    [ ((Just (identName cls), name), show (fmap (const ()) m)) | m <- members, Just name <- [nameOf m] ]
                _ -> []

        nameOf m =
            case m of
                ClassField _ -> Nothing
                ClassMethod _ name _ _ _ _ -> Just (identName name)
                ClassProcedure _ name _ _ _ -> Just (identName name)
                ClassViewer name _ _ _ _ -> Just (identName name)
                ClassAction _ name _ _ _ -> Just (identName name)
                ClassCase _ name _ _ _ -> Just (identName name)

-- | The file of the paths of a module under the folder given
pathsFileName :: FilePath -> QualifiedName -> FilePath
pathsFileName folder mName = folder </> mName <.> "twcep.json"

-- | The file of the paths of a module, if there is one
readPathsFile :: FilePath -> IO (Either String (Maybe PathsFile))
readPathsFile file = do
    exists <- doesFileExist file
    if not exists
        then return (Right Nothing)
        else either (\e -> Left (file ++ ": " ++ e)) (Right . Just) . eitherDecode <$> BL.readFile file

-- | The paths of the members of a module, named after the previous file of the module.
modulePaths :: M.Map (Identifier, Identifier) String -> Maybe PathsFile -> AnnotatedProgram SemanticAnn -> [MemberPaths]
modulePaths hashes previous program =
    [ MemberPaths cls member (fromMaybe "" (M.lookup (cls, member) hashes)) (namePaths (previousOf cls member) paths)
    | paths@(WCEPath cls member _ _ _ : _) <- groupBy ((==) `on` key) (genTransactionalWCEPS program) ]

    where

        key (WCEPath cls member _ _ _) = (cls, member)

        previousOf cls member =
            case previous of
                Just (PathsFile members) -> fromMaybe [] (M.lookup (cls, member) members)
                Nothing -> []

-- | The paths of the members of each module, named after the files of paths of the folder.
projectPaths :: FilePath -> [(QualifiedName, AnnotatedProgram SemanticAnn)] -> IO (Either String [(QualifiedName, [MemberPaths])])
projectPaths folder programs = do
    let hashes = memberHashes (map snd programs)
    named <- forM programs $ \(mName, program) -> do
        previous <- readPathsFile (pathsFileName folder mName)
        return (fmap (\p -> (mName, modulePaths hashes p program)) previous)
    return (sequence named)

-- | The paths of a project, by class and member
pathsMap :: [(QualifiedName, [MemberPaths])] -> WCEPathMap WCEPSemAnn
pathsMap named = M.fromList
    [ ((memberClass m, memberName m), M.fromList [ (name, p) | p@(WCEPath _ _ name _ _) <- memberPaths m ])
    | (_, members) <- named, m <- members ]

-- | Gives each path the name of a previous path of the same structure, or path<index>.
namePaths :: [(Identifier, Value)] -> [WCEPath WCEPSemAnn] -> [WCEPath WCEPSemAnn]
namePaths previous paths = zipWith3 rename [(0 :: Integer) ..] paths (defaults inherited)

    where

        inherited = pick previous [ blocksJSON blocks | WCEPath _ _ _ blocks _ <- paths ]

        pick _ [] = []
        pick remaining (blocks : rest) =
            let sameShape = [ p | p@(_, old) <- remaining, shape old == shape blocks ]
            in case find ((== blocks) . snd) sameShape of
                Just p -> Just (fst p) : pick (filter ((/= fst p) . fst) remaining) rest
                Nothing -> case sameShape of
                    (p : _) -> Just (fst p) : pick (filter ((/= fst p) . fst) remaining) rest
                    [] -> Nothing : pick remaining rest

        defaults names = go (S.fromList [ n | Just n <- names ]) (zip [(0 :: Integer) ..] names)

            where

                go _ [] = []
                go taken ((_, Just n) : rest) = n : go taken rest
                go taken ((idx, Nothing) : rest) =
                    let candidates = ("path" ++ show idx) : [ "path" ++ show k | k <- [(0 :: Integer) ..] ]
                        n = fromMaybe (error "unreachable") (find (`S.notMember` taken) candidates)
                    in n : go (S.insert n taken) rest

        rename _ (WCEPath cls member _ blocks ann) name = WCEPath cls member name blocks ann

-- | The blocks without their positions and the bounds of their loops.
shape :: Value -> Value
shape (Object o) = Object (KM.map shape (foldr KM.delete o ["start", "end", "from", "to"]))
shape (Array a) = Array (fmap shape a)
shape v = v

blocksJSON :: [WCEPathBlock a] -> Value
blocksJSON = toJSON . map blockJSON

blockJSON :: WCEPathBlock a -> Value
blockJSON block =
    case block of
        WCEPathCondIf blocks pos _ -> nested "if" [] blocks pos
        WCEPathCondElseIf blocks pos _ -> nested "elif" [] blocks pos
        WCEPathCondElse blocks pos _ -> nested "else" [] blocks pos
        WCEPathForLoop from to blocks pos _ -> nested "for" ["from" .= from, "to" .= to] blocks pos
        WCEPathMatchCase blocks pos _ -> nested "case" [] blocks pos
        WCEPSendMessage port pos _ -> leaf "send" ["port" .= port] pos
        WCEPathMemberFunctionCall member pos _ -> leaf "call" ["member" .= member] pos
        WCEPProcedureInvoke port procedure pos _ -> leaf "invoke" ["port" .= port, "procedure" .= procedure] pos
        WCEPAllocBox port pos _ -> leaf "alloc" ["port" .= port] pos
        WCEPFreeBox port pos _ -> leaf "free" ["port" .= port] pos
        WCEPRegularBlock pos _ -> leaf "block" [] pos
        WCEPReturn pos _ -> leaf "return" [] pos
        WCEPContinue action pos _ -> leaf "continue" ["action" .= action] pos
        WCEPReboot pos _ -> leaf "reboot" [] pos
        WCEPNoReturnCall function pos _ -> leaf "noreturn" ["function" .= function] pos
        WCEPSystemCall syscall pos _ -> leaf "syscall" ["function" .= syscall] pos

    where

        leaf :: T.Text -> [Pair] -> BlockPosition -> Value
        leaf kind fields pos = object (("kind" .= kind) : fields ++ position pos)

        nested :: T.Text -> [Pair] -> [WCEPathBlock a] -> BlockPosition -> Value
        nested kind fields blocks pos =object (("kind" .= kind) : fields ++ position pos ++ ["blocks" .= blocksJSON blocks])

        position (BlockPosition startLine startColumn endLine endColumn) =
            ["start" .= [startLine, startColumn], "end" .= [endLine, endColumn]]

-- | The pretty-printed JSON with each list of numbers on one line, as [12, 24]
compactNumberLists :: T.Text -> T.Text
compactNumberLists text =
    case T.breakOn "[" text of
        (before, after)
            | T.null after -> before
            | otherwise ->
                let (inside, rest) = T.breakOn "]" (T.drop 1 after)
                    items = T.splitOn "," inside
                in if not (T.null rest) && all (isNumber . T.strip) items
                    then before <> "[" <> T.intercalate ", " (map T.strip items) <> "]" <> compactNumberLists (T.drop 1 rest)
                    else before <> "[" <> compactNumberLists (T.drop 1 after)

    where

        isNumber item = not (T.null item) && T.all (`elem` ("-0123456789" :: String)) item

-- | The file of the paths of a module
renderPathsFile :: QualifiedName -> [MemberPaths] -> T.Text
renderPathsFile mName members =
    compactNumberLists . TE.decodeUtf8 . BL.toStrict $ encodePretty' defConfig { confCompare = keyOrder keys } $
        object [ "format" .= (1 :: Int), "module" .= mName, "members" .= map member members ]

    where

        keys = ["format", "module", "members", "class", "member", "hash", "paths", "name", "kind",
                "port", "procedure", "action", "function", "from", "to", "start", "end", "blocks"]

        member m = object [ "class" .= memberClass m, "member" .= memberName m, "hash" .= memberHash m
                          , "paths" .= [ object ["name" .= name, "blocks" .= blocksJSON blocks]
                                       | WCEPath _ _ name blocks _ <- memberPaths m ] ]
