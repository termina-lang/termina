{-# LANGUAGE OverloadedStrings #-}

-- | The execution times of the members of the classes by path, from the samples of a trace and the files of the paths.
module Runner.TraceMembers (
    MemberModel(..),
    readMemberModels,
    modelsOf,
    PathTimes(..),
    MemberTimes(..),
    memberTimes,
    membersValue,
    membersSummary,
    MeasuredRun(..),
    RemovedTime(..),
    worstTimes,
    mergeTimes,
    writeMergedTimes
) where

import Data.Aeson (Value(..), eitherDecode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (takeDirectory)

import EFP.Schedulability.WCEPath.Model (pathsFileName)
import EFP.Schedulability.WCET.Parsing (dispatchSection, membersSection, wcetFileName)
import Runner.TraceDecode (Sample(..), pathsOf)

-- | The hash of a member and its paths, each with its name and the starts of its branches.
data MemberModel = MemberModel {
    modelHash :: String,
    modelPaths :: [(String, S.Set (Int, Int))]
  } deriving (Eq, Show)

-- | The members of each of the modules given, by class and member, from the files of their paths under the folder; a
-- module with no file, or with one that cannot be read, gives none.
readMemberModels :: FilePath -> [String] -> IO (M.Map String (M.Map (String, String) MemberModel))
readMemberModels folder modules = M.fromList <$> mapM membersOf modules

  where

    membersOf mName = do
        let file = pathsFileName folder mName
        exists <- doesFileExist file
        members <- if exists then either (const M.empty) modelsOf . eitherDecode <$> BL.readFile file else return M.empty
        return (mName, members)

-- | The members of a file of paths.
modelsOf :: Value -> M.Map (String, String) MemberModel
modelsOf file = M.fromList
    [ ((cls, member), MemberModel hash [ (name, branchesOf blocks) | p <- items "paths" m, Just name <- [text "name" p]
                                       , let blocks = items "blocks" p ])
    | m <- items "members" file, Just cls <- [text "class" m], Just member <- [text "member" m], Just hash <- [text "hash" m] ]

  where

    field key v = case v of
        Object o -> KM.lookup key o
        _ -> Nothing

    text key v = case field key v of
        Just (String s) -> Just (T.unpack s)
        _ -> Nothing

    items key v = case field key v of
        Just (Array a) -> toList a
        _ -> []

    -- | The starts of the branches of some blocks, at any depth
    branchesOf blocks = S.unions (map branches blocks)

    branches block =
        let inner = branchesOf (items "blocks" block)
        in case (text "kind" block, field "start" block) of
            (Just kind, Just (Array position)) ->
                if kind `elem` ["if", "elif", "else", "case"]
                    then case [ n | Number n <- toList position ] of
                        [line, column] -> S.insert (truncate line, truncate column) inner
                        _ -> inner
                    else inner
            _ -> inner

-- | The samples of a path, in cycles: all of them, those with no interrupt and no time away from the processor, the
-- interrupts and the times away of the rest, and the samples that did not go through every branch of the path, which
-- do not measure it.
data PathTimes = PathTimes {
    pathSamples :: [Integer],
    pathClean :: [Integer],
    pathInterrupts :: Int,
    pathSwitches :: Int,
    pathSkipped :: [Integer]
  } deriving (Eq, Show)

-- | The times of a member: its hash, if its module has a file of paths, its paths by name, and the samples that match
-- no path.
data MemberTimes = MemberTimes {
    memberHash :: Maybe String,
    memberPaths :: M.Map String PathTimes,
    memberUnassigned :: Int
  } deriving (Eq, Show)

-- | The name of the only path of a member whose module has no file of paths.
unknownPaths :: String
unknownPaths = "?"

-- | The times of the members by path. A sample measures the paths whose branches it went through, all of them; a path
-- with a branch that the sample did not enter, as an if without else, only counts it as skipped. Every path of the
-- models is given, also with no samples.
memberTimes :: M.Map (String, String) MemberModel -> [Sample] -> M.Map (String, String) MemberTimes
memberTimes models = foldl' add initial

  where

    none = PathTimes [] [] 0 0 []

    initial = M.map (\m -> MemberTimes (Just (modelHash m)) (M.fromList [ (name, none) | (name, _) <- modelPaths m ]) 0) models

    add times s = M.alter (Just . place s . maybe (MemberTimes Nothing M.empty 0) id) (sampleMember s) times

    place s member = case M.lookup (sampleMember s) models of
        Nothing -> member { memberPaths = M.alter (Just . measured s . maybe none id) unknownPaths (memberPaths member) }
        Just model -> case pathsOf (modelPaths model) (sampleBranches s) of
            [] -> member { memberUnassigned = memberUnassigned member + 1 }
            names -> member { memberPaths =
                foldl' (\paths name -> M.alter (Just . into model s name . maybe none id) name paths) (memberPaths member) names }

    into model s name path =
        if maybe False (`S.isSubsetOf` sampleBranches s) (lookup name (modelPaths model))
            then measured s path
            else path { pathSkipped = sampleSelf s : pathSkipped path }

    measured s path =
        let clean = sampleInterrupts s == 0 && sampleSwitches s == 0
        in path { pathSamples = sampleSelf s : pathSamples path
                , pathClean = if clean then sampleSelf s : pathClean path else pathClean path
                , pathInterrupts = pathInterrupts path + sampleInterrupts s
                , pathSwitches = pathSwitches path + sampleSwitches s }

-- | The times of the members as the object of decoded.json, in seconds, given the frequency of the counter.
membersValue :: Integer -> M.Map (String, String) MemberTimes -> Value
membersValue frequency members = object
    [ K.fromString (cls ++ "." ++ member) .= object (
        [ "hash" .= hash | Just hash <- [memberHash times] ]
        ++ [ "paths" .= object [ K.fromString name .= pathValue path | (name, path) <- M.toList (memberPaths times) ] ]
        ++ [ "unassigned" .= memberUnassigned times | memberUnassigned times > 0 ])
    | ((cls, member), times) <- M.toList members ]

  where

    seconds :: Integer -> Double
    seconds cycles = fromIntegral cycles / fromIntegral frequency

    mean values = seconds (sum values) / fromIntegral (length values)

    pathValue path = object $
        [ "samples" .= length (pathSamples path) ]
        ++ (if null (pathSamples path) then [] else
                [ "worst" .= seconds (maximum (pathSamples path)), "mean" .= mean (pathSamples path)
                , "best" .= seconds (minimum (pathSamples path)) ])
        ++ [ "clean" .= object [ "samples" .= length (pathClean path), "worst" .= seconds (maximum (pathClean path)) ]
           | not (null (pathClean path)) ]
        ++ [ "interrupts" .= pathInterrupts path | pathInterrupts path > 0 ]
        ++ [ "switches" .= pathSwitches path | pathSwitches path > 0 ]
        ++ [ "skipped" .= object [ "samples" .= length (pathSkipped path), "worst" .= seconds (maximum (pathSkipped path)) ]
           | not (null (pathSkipped path)) ]

-- | The times of the members as lines of text, a line for each member and one for each of its paths.
membersSummary :: Integer -> M.Map (String, String) MemberTimes -> [String]
membersSummary frequency members = concat
    [ (cls ++ "." ++ member) : [ "    " ++ pad width name ++ "  " ++ pathLine path | (name, path) <- paths ]
      ++ [ "    " ++ show (memberUnassigned times) ++ " samples match no path" | memberUnassigned times > 0 ]
    | ((cls, member), times) <- M.toList members
    , let paths = M.toList (memberPaths times), let width = maximum (0 : map (length . fst) paths) ]

  where

    pad width textOf = textOf ++ replicate (width - length textOf) ' '

    pathLine path =
        let skipped = if null (pathSkipped path) then ""
                else show (length (pathSkipped path)) ++ " samples skipped a branch, worst " ++ time (maximum (pathSkipped path))
        in if null (pathSamples path)
            then "not measured" ++ (if null skipped then "" else ": " ++ skipped)
            else
                let samples = length (pathSamples path)
                    interrupted = samples - length (pathClean path)
                in show samples ++ " samples, worst " ++ time (maximum (pathSamples path))
                    ++ ", mean " ++ time (sum (pathSamples path) `div` fromIntegral samples)
                    ++ (if interrupted > 0 then ", " ++ show interrupted ++ " interrupted" else "")
                    ++ (if null skipped then "" else "; " ++ skipped)

    -- | A time in the unit that keeps it between 1 and 1000
    time :: Integer -> String
    time cycles =
        let microseconds = fromIntegral cycles * 1000000 / fromIntegral frequency :: Double
        in if microseconds >= 1000 then showFFloat (Just 2) (microseconds / 1000) " ms" else showFFloat (Just 2) microseconds " us"

-- | The run that gives some times: its platform, the versions of termina and of the OSAL that built its binary, and its
-- name.
data MeasuredRun = MeasuredRun {
    measuredPlatform :: String,
    measuredTermina :: String,
    measuredOsal :: String,
    measuredRun :: String
  }

-- | A time removed from the file of a module: its platform, its class, its member and its path, or no member and its
-- action for a dispatch, and whether the path or the action no longer exists; otherwise the code of its member has
-- changed.
data RemovedTime = RemovedTime {
    removedPlatform :: String,
    removedClass :: String,
    removedMember :: Maybe String,
    removedPath :: String,
    removedGone :: Bool
  } deriving (Eq, Show)

-- | The worst time of each path measured, in seconds, by member.
worstTimes :: Integer -> M.Map (String, String) MemberTimes -> M.Map (String, String) (M.Map String Double)
worstTimes frequency = M.map (M.mapMaybe worst . memberPaths)

  where

    worst path =
        if null (pathSamples path) then Nothing
            else Just (fromIntegral (maximum (pathSamples path)) / fromIntegral frequency)

-- | Merges the times of a run into the file of the times of a module, given the members of the module, the worst time
-- of each path measured and the worst dispatch of each action. A stored time whose path no longer exists, or taken on
-- other code of its member, is removed on every platform. A time measured replaces the stored one, unless that was
-- measured with the same versions and is greater. Gives the file and the times removed that the run did not measure.
mergeTimes :: MeasuredRun -> String -> M.Map (String, String) MemberModel -> M.Map (String, String) (M.Map String Double)
    -> M.Map (String, String) Double -> Maybe Value -> (Value, [RemovedTime])
mergeTimes run mName models paths dispatches stored = (file, removed)

  where

    -- | The sections of each platform of the stored file
    platforms = [ (plt, sections) | (plt, Object sections) <- fields (maybe KM.empty objectOf stored), plt `notElem` ["format", "module"] ]

    section name sections = case KM.lookup (K.fromString name) sections of
        Just (Object classes) -> fields classes
        _ -> []

    -- | The stored times, by platform, class, member and path, and with no member and by action for a dispatch
    entries = M.fromList (
        [ ((plt, cls, Just member, path), time)
        | (plt, sections) <- platforms, (cls, Object members) <- section membersSection sections
        , (member, Object times) <- fields members, (path, Object time) <- fields times ]
        ++ [ ((plt, cls, Nothing, action), time)
           | (plt, sections) <- platforms, (cls, Object actions) <- section dispatchSection sections
           , (action, Object time) <- fields actions ])

    objectOf v = case v of
        Object o -> o
        _ -> KM.empty

    fields o = [ (K.toString k, v) | (k, v) <- KM.toList o ]

    -- | The hash of the code that a time depends on, if its path or its action exists
    currentHash (cls, member, path) =
        case member of
            Nothing -> modelHash <$> M.lookup (cls, path) models
            Just name -> case M.lookup (cls, name) models of
                Just model -> if path `elem` map fst (modelPaths model) then Just (modelHash model) else Nothing
                Nothing -> Nothing

    textOf key time = case KM.lookup key time of
        Just (String s) -> Just (T.unpack s)
        _ -> Nothing

    -- | A time with no hash, written by hand, holds while its path exists
    holds (_, cls, member, path) time = case (currentHash (cls, member, path), textOf "hash" time) of
        (Nothing, _) -> False
        (Just _, Nothing) -> True
        (Just current, Just hash) -> current == hash

    (kept, stale) = M.partitionWithKey holds entries

    measured = M.fromList (
        [ ((measuredPlatform run, cls, Just member, path), (value, hash))
        | ((cls, member), times) <- M.toList paths, (path, value) <- M.toList times, Just hash <- [currentHash (cls, Just member, path)] ]
        ++ [ ((measuredPlatform run, cls, Nothing, action), (value, hash))
           | ((cls, action), value) <- M.toList dispatches, Just hash <- [currentHash (cls, Nothing, action)] ])

    entry (value, hash) = KM.fromList
        [ "value" .= value, "origin" .= ("measured" :: String), "hash" .= hash, "termina" .= measuredTermina run
        , "osal" .= measuredOsal run, "run" .= measuredRun run ]

    -- | With the same versions the greater of the two times holds
    merge old new@(value, _) =
        let sameVersions = textOf "origin" old == Just "measured" && textOf "termina" old == Just (measuredTermina run)
                && textOf "osal" old == Just (measuredOsal run)
            greater = case KM.lookup "value" old of
                Just (Number n) -> (realToFrac n :: Double) >= value
                _ -> False
        in if sameVersions && greater then old else entry new

    merged = M.unionWith const (M.intersectionWith merge kept measured) (M.union kept (M.map entry measured))

    removed = [ RemovedTime plt cls member path (currentHash (cls, member, path) == Nothing)
              | (key@(plt, cls, member, path), _) <- M.toList stale, not (M.member key measured) ]

    -- | The times of the members of each platform, by class, member and path
    memberTimesOf = M.fromListWith (M.unionWith (M.unionWith M.union))
        [ (plt, M.singleton cls (M.singleton member (M.singleton path time))) | ((plt, cls, Just member, path), time) <- M.toList merged ]

    -- | The dispatches of each platform, by class and action
    dispatchesOf = M.fromListWith (M.unionWith M.union)
        [ (plt, M.singleton cls (M.singleton action time)) | ((plt, cls, Nothing, action), time) <- M.toList merged ]

    platformValue plt = object (
        [ K.fromString membersSection .= classes | Just classes <- [M.lookup plt memberTimesOf] ]
        ++ [ K.fromString dispatchSection .= classes | Just classes <- [M.lookup plt dispatchesOf] ])

    file = object ([ "format" .= (1 :: Int), "module" .= mName ]
        ++ [ K.fromString plt .= platformValue plt | plt <- S.toList (M.keysSet memberTimesOf `S.union` M.keysSet dispatchesOf) ])

-- | Merges the times of a run into the file of the times of a module under the folder, and writes it if it changes.
-- Gives whether the file was written and the times removed, or the error of a file that cannot be read, which is left
-- as it is. A module with no stored file and no time measured gets no file.
writeMergedTimes :: FilePath -> MeasuredRun -> String -> M.Map (String, String) MemberModel
    -> M.Map (String, String) (M.Map String Double) -> M.Map (String, String) Double -> IO (Either String (Bool, [RemovedTime]))
writeMergedTimes folder run mName models paths dispatches = do
    let file = wcetFileName folder mName
    exists <- doesFileExist file
    -- | Read whole before the file is written again
    stored <- if exists then fmap Just . eitherDecode . BL.fromStrict <$> BS.readFile file else return (Right Nothing)
    case stored of
        Left err -> return (Left (file ++ ": " ++ err))
        Right previous -> do
            let (merged, removed) = mergeTimes run mName models paths dispatches previous
                empty = fst (mergeTimes run mName M.empty M.empty M.empty Nothing)
                written = Just merged /= previous && (exists || merged /= empty)
                keys = ["format", "module", "members", "dispatch", "value", "origin", "hash", "termina", "osal", "run", "note"]
            if written
                then do
                    createDirectoryIfMissing True (takeDirectory file)
                    BL.writeFile file (encodePretty' defConfig { confCompare = keyOrder keys } merged)
                else return ()
            return (Right (written, removed))
