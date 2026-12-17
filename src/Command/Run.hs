{-# LANGUAGE OverloadedStrings #-}

-- | termina run: builds the application if needed and runs it on its platform.
module Command.Run (
    runCmdArgsParser, runCommand, RunCmdArgs, runApplication
) where

import Command.Build (BuildCmdArgs(..), Selection(..), buildDeployment, refuseLocalFoldersInRelease, warnLocalFolders)
import Command.Dependencies (Fetching(..), FetchingCommand(..))
import Command.Project (Dependencies(..), loadProject)
import Command.Sources (LoadedProject(..))
import Command.Test (Servers(..), Target(..), Launcher(..), keepTrace, targetOf)
import Command.Provenance (terminaVersion)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest
import Configuration.Platform (Platform, xsdbServerPort)
import Runner.Coverage (readMaps, coverageArrays, linkedArrays, writeAppResult)
import Runner.Gdb (AppRun(..), runAppGdb)
import Runner.Elf (readObjects)
import Runner.Trace (readLive, traceObjects, traceOf)
import Runner.Xsdb (attachToProcessor, withXsdbSession)
import Control.Concurrent.Async (async, wait)
import Control.Monad.Except (ExceptT(..), runExceptT)
import Data.Aeson ((.=))
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Runner.Posix (waitFor)
import Runner.Servers (Server(..), readServer, gdbPortsParser, checkGdbPorts, gdbHost, xsdbHost)

import Control.Exception (AsyncException(UserInterrupt), catch, throwIO)
import Control.Monad (void, when)
import qualified Data.Text as T
import qualified Options.Applicative as O
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode(..), exitWith)
import System.FilePath ((</>))
import System.Process (createProcess, proc)

data RunCmdArgs =
    RunCmdArgs
        (Maybe ProjectProfile) -- ^ Profile of the application
        Bool -- ^ Fail instead of fetching the dependencies
        (Maybe Integer) -- ^ Seconds after which the run stops
        Bool -- ^ Run the binary of posix-gcc under gdb
        (Maybe Server) -- ^ The GDB server of the board
        [(Platform, Int)] -- ^ The port of the GDB server of some platforms
        (Maybe Server) -- ^ The XSDB command server of the PYNQ
    deriving Show

runCmdArgsParser :: O.Parser RunCmdArgs
runCmdArgsParser = RunCmdArgs
    <$> O.optional (O.option (O.eitherReader readProfile)
          ( O.long "profile" <> O.metavar "debug|release"
          <> O.help "Profile of the application (default: the one of termina.yaml)"))
    <*> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.optional (O.option O.auto
          ( O.long "timeout" <> O.metavar "SECONDS"
          <> O.help "Stop the application after SECONDS"))
    <*> O.switch (O.long "with-gdb"
        <> O.help "On posix-gcc, run the binary under gdb")
    <*> O.optional (O.option (O.eitherReader (readServer "GDB server"))
          ( O.long "gdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The GDB server of the board (default: localhost, or host.docker.internal in the container)"))
    <*> gdbPortsParser
    <*> O.optional (O.option (O.eitherReader (readServer "XSDB server"))
          ( O.long "xsdb" <> O.metavar "HOST[:PORT]"
          <> O.help "The XSDB command server that prepares the PYNQ (default: the host of the GDB server)"))

-- | Builds the application if needed and runs it until a Ctrl-C, the timeout or its end
runCommand :: Output -> RunCmdArgs -> IO ()
runCommand console (RunCmdArgs mProfile offline seconds withGdb mServer gdbPorts mXsdb) =
    runApplication console NoInstrumentation mProfile offline seconds withGdb mServer gdbPorts mXsdb

-- | Runs the application built with its instrumentation
runApplication :: Output -> Instrumentation -> Maybe ProjectProfile -> Bool -> Maybe Integer -> Bool -> Maybe Server -> [(Platform, Int)] -> Maybe Server -> IO ()
runApplication console instr mProfile offline seconds withGdb mServer gdbPorts mXsdb = do
    ports <- either (dieWithError console)return (checkGdbPorts gdbPorts)
    refuseLocalFoldersInRelease console SelectApp Nothing mProfile
    project <- loadProject console (Update (if offline then Offline else Reuse BuildCommand))
    let manifest = loadedManifest project
    plain <- maybe (dieWithError console "termina run needs an application, and the project is a library") return
        (appDeploymentIn mProfile manifest)
    let deployment = plain { deploymentConfig = instrumentationConfigFor instr (deploymentConfig plain) }
        config = deploymentConfig deployment
        withCoverage = hasCoverage config
        traced = isTraced config
        plt = deploymentPlatform deployment
        binary = outputFolder config </> "bin" </> T.unpack (name config)
        buildArgs = BuildCmdArgs False Nothing SelectApp Nothing mProfile offline NoInstrumentation
    warnLocalFolders console project [deployment]
    void (buildDeployment console buildArgs project deployment)
    host <- gdbHost mServer
    let servers = Servers (host, mServer >>= \(Server _ port) -> port) ports
                          (xsdbHost host mXsdb, mXsdb >>= \(Server _ port) -> port)
        target = targetOf plt (xsdbInit config) (withGdb || withCoverage || traced) servers
    prepared <- targetPrepare target
    either (dieWithError console)return prepared
    arrays <- if withCoverage
        then either (dieWithError console)(return . coverageArrays) =<< readMaps (outputFolder config)
        else return []
    (linked, unread) <- linkedArrays binary arrays
    maybe (return ()) (putStrLn . warnMessage console) unread
    started <- timestamp
    putStrLn (infoMessage console ("Running " ++ deploymentLabel deployment ++ "; Ctrl-C stops it"))
    case targetLauncher target of
        AsProcess -> runProcess binary
        UnderGdb gdb gdbTarget -> do
            let folder = outputFolder config </> "run"
                -- | The XSDB command server that reads the trace while the board runs
                liveServer = (\defaultPort -> (xsdbHost host mXsdb, fromMaybe defaultPort (mXsdb >>= \(Server _ port) -> port)))
                    <$> (if traced then xsdbServerPort plt else Nothing)
            createDirectoryIfMissing True folder
            stop <- newIORef False
            reader <- newIORef Nothing
            ran <- runAppGdb gdb binary gdbTarget folder (folder </> "gdb.log") seconds linked
                (if traced then traceObjects else [])
                (maybe (return ()) (\(xsdbHostName, xsdbPort) -> do
                    started' <- async (readTraceLive xsdbHostName xsdbPort binary stop)
                    writeIORef reader (Just started')) liveServer)
            writeIORef stop True
            live <- readIORef reader >>= maybe (return Nothing) (fmap Just . wait)
            ended <- timestamp
            case ran of
                Left err -> dieWithError console err
                Right run -> do
                    putStrLn (infoMessage console ("The application ended (" ++ appEnd run ++ ") after "
                        ++ show (appReboots run) ++ (if appReboots run == 1 then " reboot" else " reboots")))
                    when withCoverage $ do
                        maps <- either (dieWithError console)return =<< readMaps (outputFolder config)
                        file <- writeAppResult outputFolderName (show plt) started ended (appEnd run) (Just (appReboots run))
                            maps (appCoverage run)
                        putStrLn (infoMessage console ("The coverage of the run is in " ++ file))
                        writeCoverageReport console terminaVersion
                    when traced $ writeTrace config plt started ended run live

  where

    -- | Keeps the trace of the run, read live or from the buffers dumped at the end.
    writeTrace config plt started ended run live = do
        (reading, trace) <- case live of
            Just (Right readLiveTrace) -> return ("live" :: String, Right readLiveTrace)
            Just (Left err) -> do
                putStrLn (warnMessage console ("the trace could not be read live, and the buffers dumped at the end are kept: " ++ err))
                return ("dump", traceOf (appObjects run))
            Nothing -> return ("dump", traceOf (appObjects run))
        keepTrace console config ("app-" ++ show plt ++ "-" ++ started)
            [ "kind" .= ("app" :: String), "platform" .= show plt, "reading" .= reading, "started" .= started
            , "ended" .= ended, "end" .= appEnd run, "reboots" .= appReboots run ]
            trace

    -- | Reads the trace through the XSDB command server, from the address of the descriptor in the binary.
    readTraceLive xsdbHostName xsdbPort binary stop = do
        objects <- readObjects binary
        case objects >>= maybe (Left (binary ++ " has no termina__trace__header")) Right . M.lookup "termina__trace__header" of
            Left err -> return (Left err)
            Right address -> withXsdbSession xsdbHostName xsdbPort $ \session -> runExceptT $ do
                ExceptT (attachToProcessor session)
                ExceptT (readLive session address stop)

    -- | A posix binary without gdb, which a Ctrl-C or the timeout stops
    runProcess binary = do
        (_, _, _, process) <- createProcess (proc binary [])
        ended <- waitFor seconds process `catch` (\e -> if e == UserInterrupt then return Nothing else throwIO e)
        case ended of
            Just (ExitFailure code) -> exitWith (ExitFailure code)
            _ -> return ()
