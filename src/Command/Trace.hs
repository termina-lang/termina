-- | termina trace: builds the application with the points of the trace, in the release profile, and runs it.
module Command.Trace (
    traceCmdArgsParser, traceCommand, TraceCmdArgs
) where

import Command.Build (BuildCmdArgs(..), Selection(..), buildDeployment, selectedDeployments)
import Command.Run (runApplication)
import Command.Test (cannotRun)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest (Deployment(..))
import Configuration.Platform (Platform)
import Runner.Servers (Server, readServer, gdbPortsParser)

import Control.Monad (forM_)
import Data.Maybe (isJust)
import qualified Options.Applicative as O
import System.FilePath ((</>))

-- | Data type for the "trace" command arguments
data TraceCmdArgs =
    TraceCmdArgs
        Bool -- ^ Offline: fail instead of fetching when the lock does not match the manifest
        Bool -- ^ Only build with the trace
        (Maybe Integer) -- ^ Seconds after which the run stops
        (Maybe Server) -- ^ The GDB server of the board
        [(Platform, Int)] -- ^ The port of the GDB server of some platforms
        (Maybe Server) -- ^ The XSDB command server of the PYNQ
    deriving Show

-- | Parser for the "trace" command arguments
traceCmdArgsParser :: O.Parser TraceCmdArgs
traceCmdArgsParser = TraceCmdArgs
    <$> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.switch (O.long "build-only"
        <> O.help "Build the application with the trace in output/trace, in the release profile, without running it")
    <*> O.optional (O.option O.auto
          ( O.long "timeout" <> O.metavar "SECONDS"
          <> O.help "Stop the application after SECONDS"))
    <*> O.optional (O.option (O.eitherReader (readServer "GDB server"))
          ( O.long "gdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The GDB server of the board (default: localhost, or host.docker.internal in the container)"))
    <*> gdbPortsParser
    <*> O.optional (O.option (O.eitherReader (readServer "XSDB server"))
          ( O.long "xsdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The XSDB command server that prepares the PYNQ (default: the host of the GDB server)"))

-- | Builds the application with the trace, or builds it and runs it until a Ctrl-C, the timeout or its end
traceCommand :: Output -> TraceCmdArgs -> IO ()
traceCommand console (TraceCmdArgs offline buildOnly seconds mServer gdbPorts mXsdb)
    | buildOnly = case given of
        option : _ -> cannotRun console (option ++ " cannot be used with --build-only")
        [] -> build
    | otherwise = runApplication console Trace (Just Release) offline seconds False mServer gdbPorts mXsdb

  where

    -- | The options of the run that were given
    given = [ option | (True, option) <-
        [ (isJust seconds, "--timeout"), (isJust mServer, "--gdb"), (not (null gdbPorts), "--gdb-port"), (isJust mXsdb, "--xsdb") ] ]

    build = do
        let args = BuildCmdArgs False Nothing SelectApp Nothing (Just Release) offline Trace
        (project, deployments) <- selectedDeployments console args
        forM_ deployments $ \deployment -> do
            _ <- buildDeployment console args project deployment
            putStrLn (infoMessage console ("The traced binary of " ++ deploymentLabel deployment ++ " is in "
                ++ (outputFolder (deploymentConfig deployment) </> "bin")))
