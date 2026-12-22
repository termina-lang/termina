-- | How the binary of a deployment is launched on its platform: as a process, or under GDB on the host or on a board,
-- which an XSDB server prepares first on the platforms that need it.
module Runner.Target (
    Servers(..),
    Target(..),
    Launcher(..),
    resolveServers,
    liveTraceServer,
    targetOf
) where

import Configuration.Platform (Platform(..), gdbLaunch, xsdbServerPort)
import Runner.Gdb (GdbTarget(..))
import Runner.Servers (Server(..), ServerOptions(..), checkGdbPorts, gdbAddress, gdbHost, xsdbHost)
import Runner.Xsdb (prepareBoard)

import Control.Concurrent (threadDelay)
import Data.Maybe (fromMaybe)

-- | The host and the port of the GDB server of a board, the ports of
-- --gdb-port, and the host and the port of the XSDB server of the PYNQ, each
-- port when it is not the one of the platform
data Servers = Servers (String, Maybe Int) [(Platform, Int)] (String, Maybe Int)

-- | The servers of the options of a command, or why its ports are wrong: the host of --gdb is the one of every board
-- and its port that of one, and the XSDB server is at the host of the GDB servers unless --xsdb gives another.
resolveServers :: ServerOptions -> IO (Either String Servers)
resolveServers options = case checkGdbPorts (optionGdbPorts options) of
    Left err -> return (Left err)
    Right ports -> do
        host <- gdbHost (optionGdb options)
        return (Right (Servers (host, portOf (optionGdb options)) ports (xsdbHost host (optionXsdb options), portOf (optionXsdb options))))

  where

    portOf mServer = mServer >>= \(Server _ port) -> port

-- | The XSDB command server through which the trace of a platform is read while its board runs, and none on the
-- platforms without one.
liveTraceServer :: Platform -> Servers -> Maybe (String, Int)
liveTraceServer plt (Servers _ _ (xsdbServerHost, mXsdbPort)) =
    (\defaultPort -> (xsdbServerHost, fromMaybe defaultPort mXsdbPort)) <$> xsdbServerPort plt

-- | How the binary of a deployment is launched on a platform.
data Target = Target {
    -- | The binary runs on a board, and is read with the tools of the cross
    -- toolchain
    targetBoard :: Bool,
    targetLauncher :: Launcher,
    -- | What is done before each run
    targetPrepare :: IO (Either String ())
  }

-- | How the binary is started: as a process of posix, or under the GDB of
-- the toolchain, natively or through the GDB server of a board
data Launcher = AsProcess | UnderGdb FilePath GdbTarget

-- | The target of a platform, with the XSDB script of the deployment. On
-- posix-gcc, the binary runs under gdb when asked. A board is loaded with the
-- commands of gdbLaunch, and one prepared through XSDB is first prepared by
-- its XSDB server, which sources the script of the manifest: on the PYNQ it
-- resets the board, initializes its PS and loads its bitstream.
targetOf :: Platform -> Maybe FilePath -> Bool -> Servers -> Target
targetOf POSIXGCC _ False _ = Target False AsProcess (return (Right ()))
targetOf POSIXGCC _ True _ = Target False (UnderGdb "gdb" NativeProcess) (return (Right ()))
targetOf TestPlatform _ _ _ = error "no test runs on the test platform"
targetOf plt mScript _ servers@(Servers _ _ (xsdbServerHost, mXsdbPort)) =
    case (gdbLaunch plt, xsdbServerPort plt) of
        -- | The NOEL-V needs its device tree loaded by GRMON before each run
        (Nothing, _) -> notYetTarget plt servers
        (Just commands, Nothing) -> boardTarget plt commands servers
        (Just commands, Just defaultPort) -> (boardTarget plt commands servers) { targetPrepare = prepare (fromMaybe defaultPort mXsdbPort) }

  where

    prepare port = case mScript of
        Nothing -> return (Left ("the " ++ show plt ++ " is prepared before each run with an XSDB script, "
            ++ "and termina.yaml gives none: add xsdb-init to app, or to the test for " ++ show plt))
        Just script -> do
            -- | The reset of the board through the JTAG fails now and then, and a second try after a second goes through
            first <- prepareBoard xsdbServerHost port script
            done <- either (const (threadDelay 1000000 >> prepareBoard xsdbServerHost port script)) (return . Right) first
            return (either (Left . notPrepared port) Right done)

    notPrepared port err = "the XSDB server at " ++ xsdbServerHost ++ ":" ++ show port ++ " did not prepare the board: "
        ++ err ++ "; it is started from the root of the project with xsdb -eval \"xsdbserver start -port "
        ++ show port ++ "; vwait forever\""

-- | A board on which no test runs yet: every run stops before loading.
notYetTarget :: Platform -> Servers -> Target
notYetTarget plt servers = (boardTarget plt ["load"] servers) {
    targetPrepare = return (Left ("termina test does not run the tests on " ++ show plt ++ " yet"))
  }

-- | A board under gdb-multiarch, through its GDB server.
-- The commands given reset the board and load the binary.
boardTarget :: Platform -> [String] -> Servers -> Target
boardTarget plt commands (Servers gdb ports _) =
    Target True (UnderGdb "gdb-multiarch" (RemoteServer (gdbAddress plt ports gdb) commands)) (return (Right ()))
