{-# LANGUAGE OverloadedStrings #-}

-- | The trace of a run of the application or of a test: kept in output/trace/runs, decoded, and merged into the timing
-- of the platform of the project.
module Command.TraceRun (
    keepTrace
) where

import Command.Provenance (buildInfo, terminaVersion)
import Command.Utils
import Configuration.Configuration
import Runner.Trace (DecodedTrace(..), Trace, decodeTrace, mergePlatformTiming, platformTick, tracePoints, writeDecoded, writeTraceRun)
import Runner.TraceMembers (memberTimes, membersSummary, readMemberModels)
import Utils.InstrumentationMap (ModuleMap(..), readModuleMaps)

import Control.Monad (unless, when)
import Data.Aeson (Key, Value(..), eitherDecode)
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.FilePath

-- | Keeps the trace of a run in its folder with its decoding, and says where it is and how many items were read and
-- lost.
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
            case tracePoints moduleMaps of
                Left err -> putStrLn (warnMessage console (labelOf config ++ ": the trace was not decoded: " ++ err))
                Right points -> do
                    let osal = case KM.lookup "osal" provenance of
                            Just (String v) -> T.unpack v
                            _ -> "unknown"
                        timingName = T.unpack (platform config) <.> "timing" <.> "json"
                        timingFile = efpFolder config </> timingName
                    -- | The timing of the platform of the project, or else that of the OSAL the binary was built with
                    osalDir <- M.findWithDefault "" "TERMINA_OSAL_DIR" <$> buildInfo console (labelOf config) (outputFolder config)
                    tick <- platformTick [timingFile, osalDir </> "tests" </> "costs" </> efpFolderName </> timingName]
                    when (tick == Nothing) $ putStrLn (warnMessage console (labelOf config
                        ++ ": no timing of the platform gives the head and the tail of the tick, which stay in the activations it interrupts"))
                    let run = decodeTrace points tick (header, cores)
                    -- | The paths of the members, from the files that the build wrote
                    models <- readMemberModels (efpFolder config) (map mapModule moduleMaps)
                    let members = memberTimes models (runSamples run)
                    file <- writeDecoded folder run members
                    putStrLn (infoMessage console ("The trace decoded is in " ++ file))
                    mapM_ putStrLn (membersSummary (runFrequency run) members)
                    unless (null (platformTiming config)) $ do
                        missing <- mergePlatformTiming timingFile (T.unpack (platform config)) terminaVersion osal
                            (takeFileName folder) (platformTiming config) run
                        putStrLn (infoMessage console ("The times of the platform measured are in " ++ timingFile))
                        unless (null missing) $ putStrLn (warnMessage console (labelOf config ++ ": the trace gave no value for "
                            ++ unwords (map platformCostName missing)))
