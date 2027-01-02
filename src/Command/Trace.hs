-- | termina trace: builds the application or the tests with the points of the trace, in the release profile, and runs them.
module Command.Trace (
    traceCmdArgsParser, traceCommand, TraceCmdArgs
) where

import Command.Build (BuildCmdArgs(..), Selection(..), announce, buildDeployment, runSelectionParser, selectedDeployments, selectedTest)
import Command.Run (ApplicationRun(..), runApplication, timeoutParser)
import Command.Test (TestOptions(..), TestRun(..), modeOf, runTests, testOptionsGiven, testOptionsParser)
import Command.TraceRun (reportTraces)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest (Deployment(..))
import Runner.Servers (ServerOptions, serverOptionsGiven, serverOptionsParser)

import Control.Monad (forM_)
import Data.Maybe (isJust)
import qualified Options.Applicative as O
import System.FilePath ((</>))

-- | Data type for the "trace" command arguments
data TraceCmdArgs =
    TraceCmdArgs
        Selection -- ^ The application, a test or every test
        TestOptions
        Bool -- ^ Offline: fail instead of fetching when the lock does not match the manifest
        Bool -- ^ Only build with the trace
        Bool -- ^ Only decode again the runs kept
        (Maybe Integer) -- ^ Seconds after which the application stops
        ServerOptions
    deriving Show

-- | Parser for the "trace" command arguments
traceCmdArgsParser :: O.Parser TraceCmdArgs
traceCmdArgsParser = TraceCmdArgs
    <$> runSelectionParser
    <*> testOptionsParser
    <*> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.switch (O.long "build-only"
        <> O.help "Build with the trace in output/trace, in the release profile, without running")
    <*> O.switch (O.long "report-only"
        <> O.help "Decode again the runs in output/trace/runs and merge their times, without building nor running")
    <*> timeoutParser
    <*> serverOptionsParser

-- | Builds the application or the tests with the trace, builds them and runs them, keeping the trace of each run, or
-- decodes again the runs kept
traceCommand :: Output -> TraceCmdArgs -> IO ()
traceCommand console (TraceCmdArgs selection options offline buildOnly reportOnly seconds servers)
    | reportOnly = refuseOptions console "--report-only"
        (given ++ [ "--build-only" | buildOnly ] ++ [ "--offline" | offline ] ++ [ "--test or --tests" | notApplication ])
        >> reportTraces console
    | buildOnly = refuseOptions console "--build-only" (filter (/= "--platform") given) >> build
    | otherwise = case selection of
        SelectApp -> do
            refuseOptions console "the application" (givenOptions (testOptionsGiven options))
            runApplication console (ApplicationRun Trace (Just Release) offline seconds False servers)
        _ -> do
            refuseOptions console "the tests" (filter (== "--timeout") given)
            either (cannotRun console)
                (runTests console . TestRun (selectedTest selection) (optionPlatform options) (Just Release) False servers offline Trace)
                (modeOf (selectedTest selection) options Nothing offline)

  where

    -- | The names of the options given, but --offline
    given = givenOptions (testOptionsGiven options ++ [ (isJust seconds, "--timeout") ] ++ serverOptionsGiven servers)

    notApplication = case selection of
        SelectApp -> False
        _ -> True

    build = do
        let args = BuildCmdArgs False Nothing selection (optionPlatform options) (Just Release) offline Trace
        (project, deployments) <- selectedDeployments console args
        forM_ deployments $ \deployment -> do
            announce console deployments ("Building " ++ deploymentLabel deployment)
            _ <- buildDeployment console args project deployment
            putStrLn (infoMessage console ("The traced binary of " ++ deploymentLabel deployment ++ " is in "
                ++ (outputFolder (deploymentConfig deployment) </> "bin")))
