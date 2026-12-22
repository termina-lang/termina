{-# LANGUAGE OverloadedStrings #-}

-- | The instrumentation of a build that runs, the coverage or the trace: the probe of each run of its binary and how
-- what its runs left is kept.
module Command.Instrumented (
    Instrument(..),
    KeptRun(..),
    noInstrument,
    instrumentOf
) where

import Command.Provenance (terminaVersion)
import Command.TraceRun (keepTrace)
import Command.Utils
import Configuration.Configuration
import Configuration.Platform (Platform)
import Runner.Coverage (coverageArrays, coverageProbe, linkedArrays, readMaps, writeAppResult, writeTestResult)
import Runner.Gdb (Probe, noProbe)
import Runner.Target (Servers, liveTraceServer)
import Runner.Trace (Trace, chosenTrace, traceProbe)

import Control.Monad (forM_)
import Data.Aeson ((.=))
import qualified Data.ByteString as BS
import qualified Data.Text as T
import System.FilePath ((</>))

-- | What a run of the binary left: the case it ran, 0 for all or for the application, how it ended, the flags of the
-- coverage, the objects dumped at its end and the trace read while it ran.
data KeptRun = KeptRun {
    keptCase :: Integer,
    keptEnd :: String,
    keptFlags :: [(String, BS.ByteString)],
    keptObjects :: [(String, BS.ByteString)],
    keptLive :: Maybe (Either String Trace)
  }

-- | The instrumentation of a build, ready to run.
data Instrument = Instrument {
    -- | The probe of a run of the binary, and what gives, once the run has ended, the trace read while it ran
    instrumentProbe :: IO (Probe, IO (Maybe (Either String Trace))),
    -- | Keeps what the runs of the binary left, given when they started and ended, how they ended as a whole, and the
    -- reboots of the application
    instrumentKeep :: String -> String -> String -> Maybe Int -> [KeptRun] -> IO ()
  }

-- | The instrumentation of a build without one: its runs take no probe and leave nothing to keep.
noInstrument :: Instrument
noInstrument = Instrument (return (noProbe, return Nothing)) (\_ _ _ _ _ -> return ())

-- | The instrumentation of the build of a configuration on its platform, or why it cannot run: a build with coverage
-- needs its maps.
instrumentOf :: Output -> TerminaConfig -> Platform -> Servers -> IO (Either String Instrument)
instrumentOf console config plt servers = case instrumentation config of
    NoInstrumentation -> return (Right noInstrument)
    Trace -> return (Right (Instrument (traceProbe (liveTraceServer plt servers) binary) keepTraces))
    _ -> do
        maps <- readMaps (outputFolder config)
        case maps of
            Left err -> return (Left err)
            Right moduleMaps -> do
                (linked, unread) <- linkedArrays binary (coverageArrays moduleMaps)
                maybe (return ()) (putStrLn . warnMessage console) unread
                return (Right (Instrument (return (coverageProbe linked, return Nothing)) (keepCoverage moduleMaps)))

  where

    binary = outputFolder config </> "bin" </> T.unpack (name config)

    testName = T.unpack (name config)
    platformName = T.unpack (platform config)

    -- | One result for all the runs, whose flags are set when any of them set them, and the report again
    keepCoverage moduleMaps started ended end reboots runs = do
        let flags = mergeFlags (map keptFlags runs)
        file <- if isTestBuild config
            then writeTestResult outputFolderName testName platformName started ended end moduleMaps flags
            else writeAppResult outputFolderName platformName started ended end reboots moduleMaps flags
        putStrLn (infoMessage console ("The coverage of " ++ (if isTestBuild config then labelOf config else "the run") ++ " is in " ++ file))
        -- | The report takes every result whose stamps match the build
        writeCoverageReport console terminaVersion

    mergeFlags dumps = case dumps of
        [] -> []
        first : rest -> foldl (zipWith (\(s, a) (_, b) -> (s, BS.pack (BS.zipWith max a b)))) first rest

    -- | One folder for each run, with its trace read live or from the buffers dumped at its end
    keepTraces started ended _ reboots runs = forM_ runs $ \run -> do
        let (reading, trace, warning) = chosenTrace (keptLive run) (keptObjects run)
            selected = keptCase run
        maybe (return ()) (putStrLn . warnMessage console . ((labelOf config ++ ": ") ++)) warning
        if isTestBuild config
            then keepTrace console config
                ("test-" ++ testName ++ "-" ++ platformName ++ "-" ++ started ++ (if selected == 0 then "" else "-case" ++ show selected))
                ([ "kind" .= ("test" :: String), "test" .= testName ] ++ [ "case" .= selected | selected /= 0 ]
                    ++ [ "platform" .= platformName, "reading" .= reading, "started" .= started, "ended" .= ended, "end" .= keptEnd run ])
                trace
            else keepTrace console config ("app-" ++ platformName ++ "-" ++ started)
                [ "kind" .= ("app" :: String), "platform" .= platformName, "reading" .= reading, "started" .= started
                , "ended" .= ended, "end" .= keptEnd run, "reboots" .= reboots ]
                trace
