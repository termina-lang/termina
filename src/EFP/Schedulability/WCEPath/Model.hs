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
import Core.Tree (Child'(..), childExpressionsOf, indexExpressionsOf)
import Elaboration.AST
import Semantic.Types (SemanticAnn, getTypeSemAnn)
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

-- | The SHA-256 of each member, on the trees without annotations of its module and of the modules of the functions it
-- calls, and on the definitions of the types that the member and those functions use and of the fields of its class.
memberHashes :: [AnnotatedProgram SemanticAnn] -> M.Map (Identifier, Identifier) String
memberHashes programs =
    M.fromList [ ((cls, member), hashOf key) | key@(Just cls, member) <- M.keys table ]

    where

        table = units programs

        types = typeDefinitions programs

        moduleTexts = M.fromList (zip [0 ..] (map (unlines . map textOf) programs))

        calls key = [ (Nothing, f) | f <- maybe [] unitCalls (M.lookup key table) ]

        hashOf key =
            let reached = [ unit | k <- S.toAscList (closure calls [key]), Just unit <- [M.lookup k table] ]
                whole = S.fromList (map unitModule reached)
                sources = [ text | m <- S.toAscList whole, Just text <- [M.lookup m moduleTexts] ]
                used = closure (maybe [] definitionTypes . (`M.lookup` types)) (concatMap unitTypes reached)
                -- | The definitions of the modules already taken whole are left out
                definitions = [ definitionText def | name <- S.toAscList used, Just def <- [M.lookup name types]
                              , not (S.member (definitionModule def) whole) ]
            in "sha256:" ++ sha256Hex (BL.fromStrict (TE.encodeUtf8 (T.pack (unlines (sources ++ definitions)))))

-- | The keys reached from some keys through a relation.
closure :: Ord k => (k -> [k]) -> [k] -> S.Set k
closure next = go S.empty

    where

        go seen pending =
            case pending of
                [] -> seen
                key : rest -> if S.member key seen then go seen rest else go (S.insert key seen) (next key ++ rest)

-- | The function or the member of a class, by its class, if any, and its name
type UnitKey = (Maybe Identifier, Identifier)

-- | A function or a member of a class: the position of its module in the project, the functions its body calls and the
-- types it uses.
data Unit = Unit {
    unitModule :: Int,
    unitCalls :: [Identifier],
    unitTypes :: [Identifier]
  }

-- | The tree of an element without its annotations, as text.
textOf :: (Functor f, Show (f ())) => f b -> String
textOf = show . fmap (const ())

-- | The names of the types defined in the program that a type holds.
typeNames :: TerminaType' expr a -> [Identifier]
typeNames ty =
    case ty of
        TStruct name -> [name]
        TEnum name -> [name]
        TInterface _ name -> [name]
        TGlobal _ name -> [name]
        TArray inner _ -> typeNames inner
        TOption inner -> typeNames inner
        TResult ok err -> typeNames ok ++ typeNames err
        TStatus inner -> typeNames inner
        TMsgQueue inner _ -> typeNames inner
        TPool inner _ -> typeNames inner
        TAtomic inner -> typeNames inner
        TAtomicArray inner _ -> typeNames inner
        TDeque inner _ -> typeNames inner
        TAllocator inner -> typeNames inner
        TAtomicAccess inner -> typeNames inner
        TAtomicArrayAccess inner _ -> typeNames inner
        TDequeAccess inner -> typeNames inner
        TTestEmitter inner -> typeNames inner
        TTestChannel inner _ -> typeNames inner
        TTestPool inner _ -> typeNames inner
        TTestEmitterAccess inner -> typeNames inner
        TTestChannelAccess inner -> typeNames inner
        TReference _ inner -> typeNames inner
        TBoxSubtype inner -> typeNames inner
        TConstSubtype inner -> typeNames inner
        TFixedLocation inner -> typeNames inner
        TAccessPort inner -> typeNames inner
        TSinkPort inner _ -> typeNames inner
        TInPort inner _ -> typeNames inner
        TOutPort inner -> typeNames inner
        _ -> []

-- | The names of the types of the expressions and the objects of an element, and of some parameters.
typesUsedIn :: Foldable f => [Parameter SemanticAnn] -> f SemanticAnn -> [Identifier]
typesUsedIn params el =
    concatMap (typeNames . terminaType . paramType) params ++ foldMap (maybe [] typeNames . getTypeSemAnn) el

-- | The definition of a type: the position of its module in the project, its text and the types it names.
data Definition = Definition {
    definitionModule :: Int,
    definitionText :: String,
    definitionTypes :: [Identifier]
  }

-- | The definition of each struct, enum and interface, and that of each class, which is the one of its fields.
typeDefinitions :: [AnnotatedProgram SemanticAnn] -> M.Map Identifier Definition
typeDefinitions programs = M.fromList (concat [ concatMap (topLevel index) program | (index, program) <- zip [0 ..] programs ])

    where

        named = typeNames . terminaType

        topLevel index el =
            case el of
                TypeDefinition def@(Struct name fields _) _ ->
                    [(identName name, Definition index (textOf def) (concatMap (named . fieldType) fields))]
                TypeDefinition def@(Enum name variants _) _ ->
                    [(identName name, Definition index (textOf def) (concatMap (concatMap named . assocData) variants))]
                TypeDefinition def@(Interface _ name _ members _) _ ->
                    [(identName name, Definition index (textOf def)
                        (concat [ concatMap (named . paramType) params | InterfaceProcedure _ _ params _ _ <- members ]))]
                TypeDefinition (Class _ name members _ _) _ ->
                    let fields = [ field | ClassField field <- members ]
                    in [(identName name, Definition index (show (map (fmap (const ())) fields)) (concatMap (named . fieldType) fields))]
                _ -> []

-- | Each function and each member of a class with a body.
units :: [AnnotatedProgram SemanticAnn] -> M.Map UnitKey Unit
units programs = M.fromList (concat [ concatMap (topLevel index) program | (index, program) <- zip [0 ..] programs ])

    where

        topLevel index el =
            case el of
                Function name params _ body _ _ ->
                    [((Nothing, identName name), Unit index (functionsCalledIn body) (typesUsedIn params el))]
                TypeDefinition (Class _ cls members _ _) _ ->
                    [ ((Just (identName cls), name), Unit index (functionsCalledIn body) (identName cls : typesUsedIn (paramsOf m) m))
                    | m <- members, Just (name, body) <- [bodyOf m] ]
                _ -> []

        paramsOf m =
            case m of
                ClassField _ -> []
                ClassMethod _ _ params _ _ _ -> params
                ClassProcedure _ _ params _ _ -> params
                ClassViewer _ params _ _ _ -> params
                ClassAction _ _ param _ _ -> maybe [] (: []) param
                ClassCase _ _ params _ _ -> params

        bodyOf m =
            case m of
                ClassField _ -> Nothing
                ClassMethod _ name _ _ body _ -> Just (identName name, body)
                ClassProcedure _ name _ body _ -> Just (identName name, body)
                ClassViewer name _ _ body _ -> Just (identName name, body)
                ClassAction _ name _ body _ -> Just (identName name, body)
                ClassCase _ name _ body _ -> Just (identName name, body)

-- | The functions that a block calls, at any depth.
functionsCalledIn :: Block a -> [Identifier]
functionsCalledIn = concatMap basicBlock . blockBody

    where

        basicBlock bb =
            case simpleBlockChildren bb of
                Just children -> concatMap child children
                Nothing -> case bb of
                    RegularBlock stmts -> concatMap statement stmts
                    IfElseBlock ifc elifs els _ ->
                        concatMap expression (condIfCond ifc : map condElseIfCond elifs)
                        ++ concatMap functionsCalledIn (condIfBody ifc : map condElseIfBody elifs ++ [ condElseBody e | Just e <- [els] ])
                    ForLoopBlock _ _ from to cond body _ ->
                        concatMap expression (from : to : maybe [] (: []) cond) ++ functionsCalledIn body
                    MatchBlock e cases dflt _ ->
                        expression e ++ concatMap functionsCalledIn (map matchBody cases ++ [ b | Just (DefaultCase b _) <- [dflt] ])
                    _ -> []

        statement stmt =
            case stmt of
                DeclarationStmt _ _ _ initial _ -> concatMap expression (maybe [] (: []) initial)
                AssignmentStmt obj e _ -> concatMap expression (indexExpressionsOf elaboratedTree obj ++ [e])
                SingleExpStmt e _ -> expression e
                DiscardStmt e _ -> expression e

        child c =
            case c of
                ChildExpr e -> expression e
                ChildArg e -> expression e
                ChildConstExpr e -> expression e
                ChildObject obj -> concatMap expression (indexExpressionsOf elaboratedTree obj)
                ChildReference _ obj -> concatMap expression (indexExpressionsOf elaboratedTree obj)

        expression e =
            [ identName name | FunctionCall name _ _ <- [e] ] ++ concatMap expression (childExpressionsOf elaboratedTree e)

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
