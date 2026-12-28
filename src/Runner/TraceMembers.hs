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
    membersSummary
) where

import Data.Aeson (Value(..), eitherDecode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.List (foldl')
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Numeric (showFFloat)
import System.Directory (doesFileExist)

import EFP.Schedulability.WCEPath.Model (pathsFileName)
import Runner.TraceDecode (Sample(..), pathsOf)

-- | The hash of a member and its paths, each with its name and the starts of its branches.
data MemberModel = MemberModel {
    modelHash :: String,
    modelPaths :: [(String, S.Set (Int, Int))]
  } deriving (Eq, Show)

-- | The members of the modules given, by class and member, from the files of their paths under the folder; a module
-- with no file, or with one that cannot be read, gives none.
readMemberModels :: FilePath -> [String] -> IO (M.Map (String, String) MemberModel)
readMemberModels folder modules = M.unions <$> mapM membersOf modules

  where

    membersOf mName = do
        let file = pathsFileName folder mName
        exists <- doesFileExist file
        if exists then either (const M.empty) modelsOf . eitherDecode <$> BL.readFile file else return M.empty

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
