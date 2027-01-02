{-# LANGUAGE OverloadedStrings #-}

-- | The trace of a run of the application or of a test: kept in output/trace/runs with the maps and the paths it was
-- taken with, decoded, and merged into the times of the project.
module Command.TraceRun (
    keepTrace,
    reportTraces
) where

import Command.Provenance (buildInfo, terminaVersion)
import Command.Utils
import Configuration.Configuration
import EFP.Schedulability.MAST.Platform.Timing (timingFileName)
import EFP.Schedulability.WCEPath.Model (pathsFileName)
import EFP.Schedulability.WCET.Parsing (wcetFileName)
import Runner.Trace (DecodedTrace(..), Trace, decodeTrace, mergePlatformTiming, platformTick, readTraceRun, tracePoints, writeDecoded, writeTraceRun)
import Runner.TraceDecode (DispatchSample(..))
import Runner.TraceMembers (MeasuredRun(..), RemovedTime(..), memberTimes, membersSummary, readMemberModels, worstTimes, writeMergedTimes)
import Utils.Files (filesUnder)
import Utils.InstrumentationMap (ModuleMap(..), readModuleMaps)

import Control.Monad (filterM, forM_, unless, when)
import Data.Aeson (Key, Value(..), eitherDecode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.Set as S
import qualified Data.Text as T
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath

-- | What the decoding of the trace of a run takes besides its items.
data Decoding = Decoding {
    decodingLabel :: String,
    decodingPlatform :: String,
    -- | The versions of termina and of the OSAL that built the binary of the run
    decodingTermina :: String,
    decodingOsal :: String,
    -- | The folder that holds the folder of the maps of the points of the run
    decodingMaps :: FilePath,
    -- | The folder of the files of the paths of the run
    decodingPaths :: FilePath,
    -- | The folder of the files of the model of the project, which take the times
    decodingEfp :: FilePath,
    -- | The files of the timing of the platform, in the order they are looked up
    decodingTimingFiles :: [FilePath],
    -- | The times of the platform that the run measures, merged into the first file of the timing
    decodingPlatformTiming :: [PlatformCost]
  }

-- | The folder of the runs kept
runsFolder :: FilePath
runsFolder = outputFolderName </> "trace" </> "runs"

-- | The folder of a run that holds the files of the paths of its modules
pathsFolderName :: FilePath
pathsFolderName = "paths"

-- | The files of the timing of a platform: the one of the project and the one of the tests of costs of an OSAL.
timingFiles :: FilePath -> FilePath -> String -> [FilePath]
timingFiles efp osalDir plt = [timingFileName efp plt, timingFileName (osalDir </> "tests" </> "costs" </> efpFolderName) plt]

-- | Keeps the trace of a run in its folder, with the maps of its points and the files of the paths of its modules, and
-- decodes it. Says where it is and how many items were read and lost.
keepTrace :: Output -> TerminaConfig -> String -> [(Key, Value)] -> Either String Trace -> IO ()
keepTrace console config runName fields trace = do
    maps <- readModuleMaps "trace" (outputFolder config)
    binary <- BS.readFile (outputFolder config </> "bin" </> T.unpack (name config))
    -- | The revision of termina and the version and the revision of the OSAL that built the binary
    let provenanceFile = outputFolder config </> "provenance.json"
    hasProvenance <- doesFileExist provenanceFile
    provenance <- if hasProvenance then either (const KM.empty) id . eitherDecode <$> BL.readFile provenanceFile else return KM.empty
    let versions = [ (key, value) | key <- ["termina-revision", "osal", "osal-revision"], Just value <- [KM.lookup key provenance] ]
    case (,) <$> maps <*> trace of
        Left err -> putStrLn (warnMessage console (labelOf config ++ ": the trace of the run was not kept: " ++ err))
        Right (moduleMaps, (header, cores)) -> do
            (folder, items, lost) <- writeTraceRun outputFolderName runName (fields ++ versions) terminaVersion binary moduleMaps header cores
            putStrLn (infoMessage console ("The trace of " ++ labelOf config ++ " is in "
                ++ folder ++ ": " ++ show items ++ " items, " ++ show lost ++ " lost"))
            -- | The maps and the paths of the build, which the next build writes again
            copyFiles (outputFolder config </> "map") (folder </> "map")
            forM_ (map mapModule moduleMaps) $ \mName -> do
                let file = pathsFileName (efpFolder config) mName
                exists <- doesFileExist file
                when exists $ copyTo file (pathsFileName (folder </> pathsFolderName) mName)
            -- | The timing of the platform of the project, or else that of the OSAL the binary was built with
            osalDir <- M.findWithDefault "" "TERMINA_OSAL_DIR" <$> buildInfo console (labelOf config) (outputFolder config)
            let osal = case KM.lookup "osal" provenance of
                    Just (String v) -> T.unpack v
                    _ -> "unknown"
                plt = T.unpack (platform config)
            decodeKept console (Decoding (labelOf config) plt terminaVersion osal folder (folder </> pathsFolderName) (efpFolder config)
                (timingFiles (efpFolder config) osalDir plt) (platformTiming config)) folder (header, cores)

  where

    copyTo from to = createDirectoryIfMissing True (takeDirectory to) >> copyFile from to

    copyFiles from to = filesUnder from >>= mapM_ (\file -> copyTo (from </> file) (to </> file))

-- | Decodes the trace of a run kept in a folder: writes its decoded.json, prints the times of the members, and merges
-- them and the times of the platform that the run measures into the files of the project.
decodeKept :: Output -> Decoding -> FilePath -> Trace -> IO ()
decodeKept console decoding folder trace = do
    maps <- readModuleMaps "trace" (decodingMaps decoding)
    case maps >>= \moduleMaps -> (,) moduleMaps <$> tracePoints moduleMaps of
        Left err -> putStrLn (warnMessage console (label ++ ": the trace was not decoded: " ++ err))
        Right (moduleMaps, points) -> do
            tick <- platformTick (decodingTimingFiles decoding)
            when (tick == Nothing) $ putStrLn (warnMessage console (label
                ++ ": no timing of the platform gives the head and the tail of the tick, which stay in the activations it interrupts"))
            let run = decodeTrace points tick trace
            models <- readMemberModels (decodingPaths decoding) (map mapModule moduleMaps)
            let members = memberTimes (M.unions (M.elems models)) (runSamples run)
            file <- writeDecoded folder run members
            putStrLn (infoMessage console ("The trace decoded is in " ++ file))
            mapM_ putStrLn (membersSummary (runFrequency run) members)
            -- | The emulation of the host does not record when a task leaves the processor
            unless (decodingPlatform decoding == "posix-gcc") $ do
                let measured = MeasuredRun (decodingPlatform decoding) (decodingTermina decoding) (decodingOsal decoding) (takeFileName folder)
                    seconds cycles = fromIntegral cycles / fromIntegral (runFrequency run) :: Double
                    paths = worstTimes (runFrequency run) members
                    dispatches = M.fromListWith max [ (dispatchAction d, seconds (dispatchCost d)) | d <- runDispatches run ]
                forM_ (M.toList (M.filter (not . M.null) models)) $ \(mName, moduleModels) -> do
                    let own = M.keysSet moduleModels
                    result <- writeMergedTimes (decodingEfp decoding) measured mName moduleModels
                        (M.restrictKeys paths own) (M.restrictKeys dispatches own)
                    case result of
                        Left err -> putStrLn (warnMessage console (label ++ ": the times of the members were not merged: " ++ err))
                        Right (written, removed) -> do
                            when written $ putStrLn (infoMessage console
                                ("The times of the members measured are in " ++ wcetFileName (decodingEfp decoding) mName))
                            forM_ removed $ \r -> do
                                let (subject, gone) = case removedMember r of
                                        Just member -> ("the time of " ++ removedClass r ++ "::" ++ member ++ "::" ++ removedPath r,
                                                        "the path no longer exists")
                                        Nothing -> ("the dispatch of " ++ removedClass r ++ "::" ++ removedPath r,
                                                    "the action no longer exists")
                                putStrLn (warnMessage console (label ++ ": " ++ subject ++ " on " ++ removedPlatform r
                                    ++ " was removed: " ++ (if removedGone r then gone else "the code of the member has changed")))
            case (decodingPlatformTiming decoding, decodingTimingFiles decoding) of
                (costs@(_ : _), timingFile : _) -> do
                    missing <- mergePlatformTiming timingFile (decodingPlatform decoding) (decodingTermina decoding)
                        (decodingOsal decoding) (takeFileName folder) costs run
                    putStrLn (infoMessage console ("The times of the platform measured are in " ++ timingFile))
                    unless (null missing) $ putStrLn (warnMessage console (label ++ ": the trace gave no value for "
                        ++ unwords (map platformCostName missing)))
                _ -> return ()

  where

    label = decodingLabel decoding

-- | Decodes again the trace of every run kept, in the order they were run, with the maps and the paths kept with
-- each, and merges the times of the members into the files of the project. The times of the platform are left as
-- they are, since merging a run again would count its samples twice.
reportTraces :: Output -> IO ()
reportTraces console = do
    exists <- doesDirectoryExist runsFolder
    names <- if exists then sort <$> listDirectory runsFolder else return []
    folders <- filterM doesDirectoryExist (map (runsFolder </>) names)
    when (null folders) $ dieWithError console ("there are no runs in " ++ runsFolder)
    runs <- mapM (\folder -> (,) folder <$> readTraceRun folder) folders
    forM_ [ err | (_, Left err) <- runs ] $ \err -> putStrLn (warnMessage console ("the run was not decoded: " ++ err))
    osalDir <- fromMaybe "/opt/termina/osal" <$> lookupEnv "TERMINA_OSAL_DIR"
    forM_ (sortOn (\(_, run, _) -> textOf "started" run) [ (folder, run, trace) | (folder, Right (run, trace)) <- runs ]) $
        \(folder, run, trace) -> do
            let plt = textOf "platform" run
                isTest = textOf "kind" run == "test"
                label = if isTest then "the test " ++ textOf "test" run ++ " on " ++ plt else "the application"
                decoding mapsRoot paths = Decoding label plt (textOf "termina" run) (fromMaybe "unknown" (maybeText "osal" run))
                    mapsRoot paths efpFolderName (timingFiles efpFolderName osalDir plt) []
                -- | The build of the run, whose maps serve if they are still those of the run
                build = outputFolderName </> "trace" </> (if isTest then "tests" </> textOf "test" run </> plt else "app")
            putStrLn (infoMessage console ("Decoding the run in " ++ folder))
            kept <- doesDirectoryExist (folder </> "map")
            if kept then decodeKept console (decoding folder (folder </> pathsFolderName)) folder trace else do
                current <- readModuleMaps "trace" build :: IO (Either String [ModuleMap Value])
                let stamps = S.fromList [ (mapModule m, mapStamp m) | m <- either (const []) id current ]
                if not (S.null stamps) && stamps == runStamps run
                    then decodeKept console (decoding build efpFolderName) folder trace
                    else putStrLn (warnMessage console (label ++ ": the run in " ++ folder
                        ++ " was not decoded: it keeps no maps of its points, and those of " ++ build ++ " are of another build"))

  where

    maybeText key run = case KM.lookup key run of
        Just (String s) -> Just (T.unpack s)
        _ -> Nothing

    textOf key = fromMaybe "" . maybeText key

    -- | The stamps of the maps of the modules of a run
    runStamps run = S.fromList
        [ (T.unpack mName, T.unpack stamp)
        | Just (Array modules) <- [KM.lookup "modules" run], Object m <- foldr (:) [] modules
        , Just (String mName) <- [KM.lookup "module" m], Just (String stamp) <- [KM.lookup "stamp" m] ]
