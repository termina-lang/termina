-- | termina trace: builds the application or the tests with the points of the trace, in the release profile, and runs them.
module Command.Trace (
    traceCmdArgsParser, traceCommand, TraceCmdArgs
) where

import Command.Build (BuildCmdArgs(..), Selection(..), announce, buildDeployment, selectedDeployments)
import Command.Run (runApplication)
import Command.Test (cannotRun, modeOf, runTests)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest (Deployment(..))
import Configuration.Platform (Platform, checkPlatform)
import Runner.Servers (Server, readServer, gdbPortsParser)

import Control.Monad (forM_)
import Data.Maybe (isJust)
import qualified Options.Applicative as O
import System.FilePath ((</>))

-- | The application, a test or every test
data Target = Application | OneTest String | EveryTest
  deriving Show

-- | Data type for the "trace" command arguments
data TraceCmdArgs =
    TraceCmdArgs
        Target
        (Maybe Platform) -- ^ Only the tests on this platform
        (Maybe String) -- ^ Only this case of the test
        Bool -- ^ Run each case in a process of its own
        Bool -- ^ Offline: fail instead of fetching when the lock does not match the manifest
        Bool -- ^ Only build with the trace
        (Maybe Integer) -- ^ Seconds after which the application stops
        (Maybe Server) -- ^ The GDB server of the board
        [(Platform, Int)] -- ^ The port of the GDB server of some platforms
        (Maybe Server) -- ^ The XSDB command server of the PYNQ
    deriving Show

-- | Parser for the "trace" command arguments
traceCmdArgsParser :: O.Parser TraceCmdArgs
traceCmdArgsParser = TraceCmdArgs
    <$> targetParser
    <*> O.optional (O.option (O.maybeReader checkPlatform)
          ( O.long "platform" <> O.metavar "PLATFORM"
          <> O.help "Only the tests on this platform"))
    <*> O.optional (O.strOption
          ( O.long "case" <> O.metavar "INSTANCE.CASE"
          <> O.help "Only this case of the test"))
    <*> O.switch (O.long "isolated"
        <> O.help "Run each case of the tests in a process of its own, with a trace each")
    <*> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.switch (O.long "build-only"
        <> O.help "Build with the trace in output/trace, in the release profile, without running")
    <*> O.optional (O.option O.auto
          ( O.long "timeout" <> O.metavar "SECONDS"
          <> O.help "Stop the application after SECONDS"))
    <*> O.optional (O.option (O.eitherReader (readServer "GDB server"))
          ( O.long "gdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The host of the GDB servers of the boards, or the host and the port of the server of a single board (default: localhost, or host.docker.internal in the container)"))
    <*> gdbPortsParser
    <*> O.optional (O.option (O.eitherReader (readServer "XSDB server"))
          ( O.long "xsdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The XSDB command server that prepares the PYNQ (default: the host of the GDB server)"))

  where

    targetParser =
          (OneTest <$> O.strOption (O.long "test" <> O.metavar "NAME" <> O.help "One test, on every platform of its list"))
      O.<|> O.flag' EveryTest (O.long "tests" <> O.help "Every test")
      O.<|> pure Application

-- | Builds the application or the tests with the trace, or builds them and runs them, keeping the trace of each run
traceCommand :: Output -> TraceCmdArgs -> IO ()
traceCommand console (TraceCmdArgs target mPlatform mCase isolated offline buildOnly seconds mServer gdbPorts mXsdb)
    | buildOnly = refuse "--build-only" (filter (`notElem` ["--platform"]) given) >> build
    | otherwise = case target of
        Application -> do
            refuse "the application" (filter (`elem` ["--platform", "--case", "--isolated"]) given)
            runApplication console Trace (Just Release) offline seconds False mServer gdbPorts mXsdb
        _ -> do
            refuse "the tests" (filter (== "--timeout") given)
            either (cannotRun console) (runTests console (testName target) mPlatform (Just Release) False mServer gdbPorts mXsdb offline Trace)
                (modeOf (testName target) mCase isolated Nothing offline)

  where

    -- | The names of the options given, but --offline
    given = [ option | (True, option) <-
        [ (isJust mPlatform, "--platform"), (isJust mCase, "--case"), (isolated, "--isolated"), (isJust seconds, "--timeout")
        , (isJust mServer, "--gdb"), (not (null gdbPorts), "--gdb-port"), (isJust mXsdb, "--xsdb") ] ]

    refuse what options = case options of
        option : _ -> cannotRun console (option ++ " cannot be used with " ++ what)
        [] -> return ()

    testName t = case t of
        OneTest n -> Just n
        _ -> Nothing

    selection = case target of
        Application -> SelectApp
        OneTest n -> SelectTest n
        EveryTest -> SelectTests

    build = do
        let args = BuildCmdArgs False Nothing selection mPlatform (Just Release) offline Trace
        (project, deployments) <- selectedDeployments console args
        forM_ deployments $ \deployment -> do
            announce console deployments ("Building " ++ deploymentLabel deployment)
            _ <- buildDeployment console args project deployment
            putStrLn (infoMessage console ("The traced binary of " ++ deploymentLabel deployment ++ " is in "
                ++ (outputFolder (deploymentConfig deployment) </> "bin")))
