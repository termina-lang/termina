-- | The executor of GDB: it drives GDB through GDB/MI, stops the binary of a
-- test at termina__test__init to write the case to run, waits for the end or
-- for an exception, and dumps the header and the area of the record by their
-- symbols; it also runs an application up to a Ctrl-C or a timeout. Both
-- launch the binary, interrupt it and collect what the probe of their
-- instrumentation asks in the same way. It runs a board through its GDB
-- server, and a posix binary under the native gdb.
module Runner.Gdb (
    GdbTarget(..), GdbSetup(..), GdbEnd(..), GdbRun(..), runGdb, AppRun(..), runAppGdb, rebootCause, Probe(..), noProbe, Dumped
) where

import Runner.Mi

import Control.Exception (AsyncException(UserInterrupt), IOException, catch, finally, throwIO, try)
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef)
import Data.List (intercalate, stripPrefix)
import GHC.Clock (getMonotonicTime)
import System.FilePath ((</>), (<.>))
import System.IO
import System.Process
import System.Timeout (timeout)

-- | Where the binary runs
data GdbTarget =
    NativeProcess -- ^ a posix binary under the native gdb
    | RemoteServer String [String] -- ^ the address of the GDB server and the commands that load the binary
  deriving (Eq, Show)

-- | What an instrumentation asks of a run under GDB: the arrays, with their sizes, set to zero when the binary starts
-- and dumped when it stops, the objects dumped when it stops, and what to do when it starts, when it stops, and each
-- time it reaches its reboot and before it goes on, with the target stopped. The probes of two instrumentations are put
-- together with <>.
data Probe = Probe {
    probeArrays :: [(String, Integer)],
    probeObjects :: [String],
    probeAtStart :: IO (),
    probeAtStop :: IO (),
    probeAtReboot :: IO ()
  }

instance Semigroup Probe where
    a <> b = Probe (probeArrays a ++ probeArrays b) (probeObjects a ++ probeObjects b)
                   (probeAtStart a >> probeAtStart b) (probeAtStop a >> probeAtStop b)
                   (probeAtReboot a >> probeAtReboot b)

instance Monoid Probe where
    mempty = noProbe

-- | The probe of a run without instrumentation.
noProbe :: Probe
noProbe = Probe [] [] (return ()) (return ()) (return ())

-- | Where the run ended
data GdbEnd =
    AtEnd -- ^ at termina__test__end
    | AtReboot -- ^ at termina__exec__reboot, after an exception
    | AtTimeout -- ^ interrupted by the runner at the timeout
    | Crashed String -- ^ stopped by a signal, as a fault of a posix process
  deriving (Eq, Show)

data GdbRun = GdbRun {
    gdbEnd :: GdbEnd,
    gdbRecord :: BS.ByteString, -- ^ the header followed by the area
    gdbBacktrace :: [String], -- ^ the frames at termina__exec__reboot
    gdbCoverage :: [(String, BS.ByteString)], -- ^ the bytes of each array of the coverage, by its symbol
    gdbObjects :: Dumped -- ^ the bytes of each object dumped at the end, by its symbol
  } deriving (Eq, Show)

-- | The seconds to reach termina__test__init, which include the load of the binary
startLimit :: Int
startLimit = 120

-- | The seconds that GDB has to stop the target after an interrupt and to answer a command
answerLimit :: Int
answerLimit = 10

-- | A session of GDB: its input, its output, the log of every line it writes, and the token of its last command;
-- each command waits for the result that carries its token before the next is sent
data Session = Session Handle Handle Handle (IORef Integer)

-- | What a run under GDB is given: the GDB to run, the binary, where it runs, the folder of its dumps and the file of
-- the log of GDB.
data GdbSetup = GdbSetup {
    setupGdb :: FilePath,
    setupBinary :: FilePath,
    setupTarget :: GdbTarget,
    setupFolder :: FilePath,
    setupLog :: FilePath
  }

-- | Starts the binary with its breakpoints and runs it to the function where its run begins, sets the arrays of the
-- probe to zero and runs the start of the probe; gives the arrays that the binary has.
launch :: Session -> GdbTarget -> String -> [String] -> Probe -> IO (Either String [(String, Integer)])
launch session target entry breakpoints probe = do
    setup <- start session target (entry : breakpoints)
    case setup of
        Left err -> return (Left err)
        Right () -> do
            first <- awaitStop session (Just startLimit)
            case first of
                Just stop | stopFunction stop == Just entry -> do
                    linked <- clearArrays session (probeArrays probe)
                    probeAtStart probe
                    return (Right linked)
                Just stop -> return (Left ("the binary stopped before " ++ entry ++ ": " ++ describeStop stop))
                Nothing -> return (Left ("the binary did not reach " ++ entry ++ " in " ++ show startLimit ++ " s"))

-- | Stops the target that runs, and says whether it stopped.
interrupt :: Session -> IO Bool
interrupt session = do
    _ <- command session "-exec-interrupt"
    maybe False (const True) <$> awaitStop session (Just answerLimit)

-- | The objects that a probe asks to dump at the end of a run, by their symbols, or why they could not be dumped, which
-- does not fail the run, since the probe may have read them while the target ran.
type Dumped = Either String [(String, BS.ByteString)]

-- | With the target stopped at the end of the run, runs the stop of the probe and dumps its arrays and its objects.
collect :: Session -> FilePath -> Probe -> [(String, Integer)] -> IO (Either String ([(String, BS.ByteString)], Dumped))
collect session folder probe linked = do
    probeAtStop probe
    flags <- dumpArrays session folder linked
    objects <- dumpObjects session folder (probeObjects probe)
    return ((\f -> (f, objects)) <$> flags)

-- | Runs the binary of a test once under GDB, with the case to select, the timeout from the stop at
-- termina__test__init and the probe of its instrumentation
runGdb :: GdbSetup -> Integer -> Maybe Integer -> Probe -> IO (Either String GdbRun)
runGdb (GdbSetup gdb binary target folder logFile) selectedCase seconds probe =
    withSession gdb binary logFile False $ \session -> do
        launched <- launch session target "termina__test__init" ["termina__test__end", "termina__exec__reboot"] probe
        case launched of
            Left err -> return (Left err)
            Right linked -> do
                selected <- sequenceAll session [
                    "-gdb-set var termina__test__header.selected_case = " ++ show selectedCase,
                    "-exec-continue" ]
                either (return . Left) (const (finish session linked)) selected

  where

    headerFile = folder </> "header.bin"
    areaFile = folder </> "area.bin"

    -- | The stop after the case was written, the backtrace at an exception, and the dumps
    finish session linked = do
        stop <- awaitStop session (fromIntegral <$> seconds)
        endOf <- case stop of
            Nothing -> do
                stopped <- interrupt session
                return (if stopped then Right AtTimeout else Left "the target did not stop after the interrupt at the timeout")
            Just s -> return $ case (stopReason s, stopFunction s) of
                ("breakpoint-hit", Just "termina__test__end") -> Right AtEnd
                ("breakpoint-hit", Just "termina__exec__reboot") -> Right AtReboot
                ("signal-received", _) -> Right (Crashed (maybe "a signal" id (miText "signal-name" (stopResults s))))
                _ -> Left ("the binary ended without reaching termina__test__end: " ++ describeStop s)
        case endOf of
            Left err -> return (Left err)
            Right end -> do
                -- | The probe stops before the backtrace and the dumps go through the debug port
                collected <- collect session folder probe linked
                frames <- if end == AtReboot || isCrash end then backtrace session else return []
                -- | The area is declared without its size in the headers of the OSAL,
                -- which an older GDB takes from the file it is stopped in
                dumped <- sequenceAll session [
                    console ("dump binary memory " ++ headerFile
                             ++ " (char*)&termina__test__header (char*)&termina__test__header+sizeof(termina__test__header)"),
                    console ("dump binary memory " ++ areaFile
                             ++ " (char*)&termina__test__area (char*)&termina__test__area+termina__test__capacity") ]
                case dumped of
                    Left err -> return (Left ("the record could not be dumped: " ++ err))
                    Right () -> do
                        bytes <- BS.append <$> BS.readFile headerFile <*> BS.readFile areaFile
                        return (uncurry (GdbRun end bytes frames) <$> collected)

    isCrash end =
        case end of
            Crashed _ -> True
            _ -> False

    backtrace session = map frameText <$> stackFrames session

    frameText f =
        let level = maybe "?" id (miText "level" f)
            function = maybe "??" id (miText "func" f)
            place = case (miText "file" f, miText "line" f) of
                (Just file, Just line) -> " at " ++ file ++ ":" ++ line
                _ -> ""
        in "#" ++ level ++ " " ++ function ++ place

-- | The frames of the stack of the stopped target, innermost first.
stackFrames :: Session -> IO [[(String, MiValue)]]
stackFrames session = do
    answer <- command session "-stack-list-frames"
    return $ case answer of
        Right results -> case miField "stack" results of
            Just (MiList frames) -> [ f | MiTuple f <- frames ]
            _ -> []
        Left _ -> []

-- | The cause of a reboot, from the functions of the stack at termina__exec__reboot, innermost first: the exception
-- raised by the OSAL, or the member that executes the reboot statement.
rebootCause :: [String] -> String
rebootCause functions =
    case drop 1 (dropWhile (/= "termina__shared__except__raise") functions) of
        raiser : _ -> "exception " ++ maybe raiser id (stripPrefix "termina__except__" raiser)
        [] -> case drop 1 functions of
            caller : _ -> "reboot statement in " ++ member caller
            [] -> "reboot statement"

  where

    -- | The member of a class from its name in C, as CMonitor__check
    member name = case breakOn name of
        (cls, Just rest) -> cls ++ "." ++ rest
        (whole, Nothing) -> whole

    breakOn name = case name of
        '_' : '_' : rest -> ("", Just rest)
        c : rest -> let (before, after) = breakOn rest in (c : before, after)
        [] -> ("", Nothing)

-- | The end of a run of the application, the cause of each of its reboots, the flags of the coverage of all its
-- stretches and the objects dumped at its end
data AppRun = AppRun {
    appEnd :: String,
    appReboots :: [String],
    appCoverage :: [(String, BS.ByteString)],
    appObjects :: Dumped
  } deriving (Eq, Show)

-- | Runs the application under GDB up to a Ctrl-C, the timeout or its end, with the probe of its instrumentation, whose
-- start is the first start of the application.
runAppGdb :: GdbSetup -> Maybe Integer -> Probe -> IO (Either String AppRun)
runAppGdb (GdbSetup gdb binary target folder logFile) seconds probe =
    withSession gdb binary logFile True $ \session -> do
        launched <- launch session target appStart ["termina__exec__reboot"] probe
        case launched of
            Left err -> return (Left err)
            Right linked -> do
                now <- getMonotonicTime
                let deadline = (\s -> now + fromIntegral s) <$> seconds
                continued <- command session "-exec-continue"
                either (return . Left) (const (watch session deadline linked False [] [])) continued

  where

    -- | The function that every platform calls to start the application, after its startup code
    appStart = "termina__app__init"

    -- | Handles the stops of the application; rebooting is set from a reboot to the next start
    watch session deadline linked rebooting reboots gathered = do
        now <- getMonotonicTime
        let remaining = (\d -> max 0 (ceiling (d - now))) <$> deadline
        stopped <- (if remaining == Just 0 then return (Right Nothing) else Right <$> awaitStop session remaining)
            `catch` (\e -> if e == UserInterrupt then return (Left ()) else throwIO e)
        case stopped of
            -- | A Ctrl-C or the timeout
            Left () -> interrupted session linked reboots gathered "interrupted"
            Right Nothing -> interrupted session linked reboots gathered "timeout"
            Right (Just stop) -> case (stopReason stop, stopFunction stop) of
                ("breakpoint-hit", Just "termina__exec__reboot") -> do
                    cause <- rebootCause . map (maybe "??" id . miText "func") <$> stackFrames session
                    dumped <- dumpArrays session folder linked
                    _ <- clearArrays session linked
                    probeAtReboot probe
                    continued <- command session "-exec-continue"
                    case (dumped, continued) of
                        (Left err, _) -> return (Left err)
                        (_, Left err) -> return (Left err)
                        (Right flags, Right _) -> watch session deadline linked True (reboots ++ [cause]) (merge gathered flags)
                ("breakpoint-hit", Just f) | f == appStart -> do
                    continued <- command session "-exec-continue"
                    either (return . Left) (const (watch session deadline linked False reboots gathered)) continued
                -- | The trap that the reboot of a debug build raises on posix
                ("signal-received", _) | rebooting && miText "signal-name" (stopResults stop) == Just "SIGTRAP" -> do
                    continued <- command session "-exec-continue"
                    either (return . Left) (const (watch session deadline linked False reboots gathered)) continued
                ("signal-received", _) -> afterStop session linked reboots gathered
                    ("signal " ++ maybe "" id (miText "signal-name" (stopResults stop)))
                _ -> return (Right (AppRun (describeStop stop) reboots gathered (Right [])))

    interrupted session linked reboots gathered why = do
        _ <- interrupt session
        afterStop session linked reboots gathered why

    -- | The flags and the objects of the application once it has stopped
    afterStop session linked reboots gathered why = do
        collected <- collect session folder probe linked
        return ((\(flags, objects) -> AppRun why reboots (merge gathered flags) objects) <$> collected)

    -- | A flag is set when it was set in any stretch
    merge gathered flags =
        if null gathered then flags
        else zipWith (\(s, a) (_, b) -> (s, BS.pack (BS.zipWith max a b))) gathered flags

-- | Runs GDB on the binary with its log, in a process group of its own when asked, and makes it exit at the end
withSession :: FilePath -> FilePath -> FilePath -> Bool -> (Session -> IO (Either String a)) -> IO (Either String a)
withSession gdb binary logFile ownGroup run = do
    started <- try (createProcess (proc gdb ["--interpreter=mi3", "-nx", "-q", binary]) {
            std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = ownGroup })
    case started of
        Left err -> return (Left ("could not run " ++ gdb ++ ": " ++ show (err :: IOException)))
        Right (Just input, Just output, Just errors, process) ->
            withFile logFile WriteMode $ \logHandle -> do
                hSetBuffering input LineBuffering
                hClose errors
                tokens <- newIORef 0
                let session = Session input output logHandle tokens
                run session `finally` do
                    _ <- try (command session "-gdb-exit") :: IO (Either IOException (Either String [(String, MiValue)]))
                    ended <- timeout (answerLimit * 1000000) (waitForProcess process)
                    case ended of
                        Just _ -> return ()
                        Nothing -> terminateProcess process >> () <$ waitForProcess process
        Right _ -> return (Left ("could not open the pipes to " ++ gdb))

-- | Prepares GDB, connects it to the target, sets the breakpoints and starts the binary
start :: Session -> GdbTarget -> [String] -> IO (Either String ())
start session target breakpoints =
    sequenceAll session $
        ["-gdb-set mi-async on", "-gdb-set confirm off", "-gdb-set pagination off"]
        ++ (case target of
                -- | The signals that the OSAL of posix uses for its clock and its
                -- interrupts, and the faults that it turns into exceptions
                NativeProcess -> ["-gdb-set startup-with-shell off",
                                  console "handle SIGALRM SIGUSR1 SIGUSR2 SIGSEGV SIGBUS SIGFPE SIGILL nostop noprint pass"]
                RemoteServer address loading ->
                    ["-gdb-set tcp auto-retry off", "-target-select extended-remote " ++ address] ++ map console loading)
        ++ [ "-break-insert " ++ symbol | symbol <- breakpoints ]
        ++ [ case target of
                NativeProcess -> "-exec-run"
                RemoteServer _ _ -> "-exec-continue" ]

-- | Sets the arrays of the coverage to zero, and gives those that the binary has
clearArrays :: Session -> [(String, Integer)] -> IO [(String, Integer)]
clearArrays session arrays = concat <$> mapM (\array@(symbol, size) -> do
    answer <- command session ("-data-write-memory-bytes &" ++ symbol ++ " 00 " ++ show size)
    return [ array | Right _ <- [answer] ]) arrays

-- | The bytes of the arrays of the coverage, dumped to the folder by their symbols
dumpArrays :: Session -> FilePath -> [(String, Integer)] -> IO (Either String [(String, BS.ByteString)])
dumpArrays session folder arrays =
    either (\err -> Left ("the coverage flags could not be dumped: " ++ err)) Right
        <$> dumpMemory session folder [ (symbol, show size) | (symbol, size) <- arrays ]

-- | The bytes of the objects, each of the size of its type, dumped to the folder by their symbols
dumpObjects :: Session -> FilePath -> [String] -> IO (Either String [(String, BS.ByteString)])
dumpObjects session folder symbols =
    either (\err -> Left ("the objects " ++ unwords symbols ++ " could not be dumped: " ++ err)) Right
        <$> dumpMemory session folder [ (symbol, "sizeof(" ++ symbol ++ ")") | symbol <- symbols ]

-- | The bytes of each symbol, as many as the expression of its size gives, dumped to the folder by their symbols
dumpMemory :: Session -> FilePath -> [(String, String)] -> IO (Either String [(String, BS.ByteString)])
dumpMemory _ _ [] = return (Right [])
dumpMemory session folder regions = do
    dumped <- sequenceAll session
        [ console ("dump binary memory " ++ file symbol ++ " (char*)&" ++ symbol ++ " (char*)&" ++ symbol ++ "+" ++ size)
        | (symbol, size) <- regions ]
    case dumped of
        Left err -> return (Left err)
        Right () -> Right <$> mapM (\(symbol, _) -> (,) symbol <$> BS.readFile (file symbol)) regions

  where

    file symbol = folder </> symbol <.> "bin"

-- | A command of the console through GDB/MI
console :: String -> String
console text = "-interpreter-exec console " ++ miEscape text

-- | The commands one after another, up to the first that fails
sequenceAll :: Session -> [String] -> IO (Either String ())
sequenceAll session commands =
    case commands of
        [] -> return (Right ())
        c : rest -> do
            answer <- command session c
            case answer of
                Left err -> return (Left (c ++ ": " ++ err))
                Right _ -> sequenceAll session rest

-- | Sends a command with a token of its own and waits for the result that carries it, so that the late result of a
-- command that got no answer in time is not taken for the result of the next one
command :: Session -> String -> IO (Either String [(String, MiValue)])
command session@(Session input _ _ tokens) text = do
    token <- atomicModifyIORef' tokens (\last' -> (last' + 1, last' + 1))
    hPutStrLn input (show token ++ text)
    answer <- awaitRecord session (Just answerLimit) (isResultOf token)
    return $ case answer of
        Just (MiResult _ "error" results) -> Left (maybe "error" id (miText "msg" results))
        Just (MiResult _ _ results) -> Right results
        _ -> Left ("no answer in " ++ show answerLimit ++ " s")

  where

    isResultOf token r = case r of
        MiResult (Just answered) _ _ -> answered == token
        _ -> False

data Stop = Stop {
    stopReason :: String,
    stopFunction :: Maybe String,
    stopResults :: [(String, MiValue)]
  }

-- | The next stop of the target, if it comes within the limit
awaitStop :: Session -> Maybe Int -> IO (Maybe Stop)
awaitStop session limit = do
    found <- awaitRecord session limit isStop
    return $ case found of
        Just (MiAsync _ _ results) ->
            let frame = case miField "frame" results of
                    Just (MiTuple f) -> miText "func" f
                    _ -> Nothing
            in Just (Stop (maybe "" id (miText "reason" results)) frame results)
        _ -> Nothing

  where

    isStop r = case r of
        MiAsync '*' "stopped" _ -> True
        _ -> False

describeStop :: Stop -> String
describeStop s =
    intercalate ", " ([stopReason s] ++ maybe [] (\f -> ["in " ++ f]) (stopFunction s)
        ++ maybe [] (\c -> ["exit code " ++ c]) (miText "exit-code" (stopResults s)))

-- | Reads the lines of GDB, writing each one to the log, up to the first that
-- the predicate takes, or nothing at the limit or at the end of the output
awaitRecord :: Session -> Maybe Int -> (MiRecord -> Bool) -> IO (Maybe MiRecord)
awaitRecord (Session _ output logHandle _) limit wanted =
    let loop = do
            line <- try (hGetLine output) :: IO (Either IOException String)
            case line of
                Left _ -> return Nothing
                Right text -> do
                    hPutStrLn logHandle text
                    let r = parseMiLine text
                    if wanted r then return (Just r) else loop
    in case limit of
        Nothing -> loop
        Just s -> maybe Nothing id <$> timeout (s * 1000000) loop
