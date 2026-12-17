-- | termina trace: builds the application with the points of the trace, in the release profile.
module Command.Trace (
    traceCmdArgsParser, traceCommand, TraceCmdArgs
) where

import Command.Build (BuildCmdArgs(..), Selection(..), buildDeployment, selectedDeployments)
import Command.Test (cannotRun)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest (Deployment(..))

import Control.Monad (forM_, unless)
import qualified Options.Applicative as O
import System.FilePath ((</>))

-- | Data type for the "trace" command arguments
data TraceCmdArgs =
    TraceCmdArgs
        Bool -- ^ Offline: fail instead of fetching when the lock does not match the manifest
        Bool -- ^ Only build with the trace
    deriving Show

-- | Parser for the "trace" command arguments
traceCmdArgsParser :: O.Parser TraceCmdArgs
traceCmdArgsParser = TraceCmdArgs
    <$> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.switch (O.long "build-only"
        <> O.help "Build the application with the trace in output/trace, in the release profile, without running it")

-- | Builds the application with the trace.
traceCommand :: Output -> TraceCmdArgs -> IO ()
traceCommand console (TraceCmdArgs offline buildOnly) = do
    unless buildOnly $ cannotRun console "the traced application cannot be run yet: build it with --build-only"
    let args = BuildCmdArgs False Nothing SelectApp Nothing (Just Release) offline Trace
    (project, deployments) <- selectedDeployments console args
    forM_ deployments $ \deployment -> do
        _ <- buildDeployment console args project deployment
        putStrLn (infoMessage console ("The traced binary of " ++ deploymentLabel deployment ++ " is in "
            ++ (outputFolder (deploymentConfig deployment) </> "bin")))
