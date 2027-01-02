{-# LANGUAGE OverloadedStrings #-}

-- | The trace of a run, read from the recorder of the OSAL and kept in output/trace/runs.
module Runner.Trace (
    traceObjects,
    TraceHeader(..),
    Trace,
    parseHeader,
    coreItems,
    itemsRead,
    traceOf,
    readLive,
    traceProbe,
    chosenTrace,
    writeTraceRun,
    readTraceRun,
    tracePoints,
    DecodedTrace(..),
    decodeTrace,
    platformTick,
    writeDecoded,
    mergePlatformTiming
) where

import Data.Aeson (Value(..), eitherDecode, object, withObject, (.:), (.:?), (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.List (foldl')
import qualified Data.Text as T
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), (<.>), takeDirectory)

import Configuration.Configuration (PlatformCost(..), platformCostName)

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, poll, wait, waitCatch)
import Control.Monad (void)
import Control.Monad.Except (ExceptT(..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M

import Runner.Elf (readObjects)
import Runner.Gdb (Dumped, Probe(..))
import Runner.TraceDecode
import Runner.TraceMembers (MemberTimes, membersValue)
import Runner.Xsdb (XsdbSession, attachToProcessor, readMemoryWords, withXsdbSession)
import Utils.Compression (gunzip, gzip)
import Utils.Hash (sha256Hex)
import Utils.InstrumentationMap (ModuleMap(..))

-- | The symbols of the descriptor and of the buffers of the recorder.
traceObjects :: [String]
traceObjects = ["termina__trace__header", "termina__trace__buffers"]

-- | The fields of the descriptor that the reader needs.
data TraceHeader = TraceHeader {
    headerCores :: Int,
    headerItems :: Int,
    headerFrequency :: Integer,
    headerTick :: Integer
  } deriving (Eq, Show)

-- | The descriptor of a run and the items of each core with the items lost.
type Trace = (TraceHeader, [(BS.ByteString, Integer)])

-- | The kind of the record that gives the number of items lost before the next one.
gapKind :: Word32
gapKind = 15

-- | The little-endian word at the given offset.
word32At :: BS.ByteString -> Int -> Word32
word32At bytes offset =
    foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bytes (offset + i))) 0 [0 .. 3]

-- | Parses the magic, the version, the cores, the capacity, the frequency and the tick of the descriptor.
parseHeader :: BS.ByteString -> Either String TraceHeader
parseHeader bytes
    | BS.length bytes < 28 = Left "the descriptor of the trace is too short"
    | BS.take 8 bytes /= "TRMTRACE" = Left "the descriptor of the trace has no magic: the recorder did not start"
    | word32At bytes 8 /= 1 = Left ("the version " ++ show (word32At bytes 8) ++ " of the descriptor of the trace is not supported")
    | otherwise = Right (TraceHeader (fromIntegral (word32At bytes 12)) (fromIntegral (word32At bytes 16))
        (fromIntegral (word32At bytes 20)) (fromIntegral (word32At bytes 24)))

-- | The items of each core in the order they were written, after a gap record if the ring wrapped, and the items lost.
coreItems :: TraceHeader -> BS.ByteString -> Either String [(BS.ByteString, Integer)]
coreItems header buffers
    | BS.length buffers /= cores * bufferSize = Left ("the buffers of the trace take " ++ show (BS.length buffers)
        ++ " bytes, and the descriptor gives " ++ show cores ++ " of " ++ show capacity ++ " items")
    | otherwise = Right (map core [0 .. cores - 1])

    where

        cores = headerCores header
        capacity = headerItems header
        bufferSize = 8 + 8 * capacity

        core n =
            let buffer = BS.take bufferSize (BS.drop (n * bufferSize) buffers)
                written = fromIntegral (word32At buffer 0) :: Integer
                valid = min written (fromIntegral capacity)
                lost = written - valid
                first = fromIntegral ((written - valid) `mod` fromIntegral capacity)
                ring = BS.drop 8 buffer
                ordered = BS.take (fromIntegral valid * 8) (BS.drop (first * 8) ring <> BS.take (first * 8) ring)
                gap = BL.toStrict (BB.toLazyByteString (BB.word32LE gapKind <> BB.word32LE (fromIntegral lost .&. 0xFFFFFFFF)))
            in ((if lost > 0 then gap else BS.empty) <> ordered, lost)

-- | Reads the trace while the target runs, from the address of the descriptor, in rounds until the flag is set and once
-- more, and counts the rounds it ends.
readLive :: XsdbSession -> Integer -> IORef Bool -> IORef Integer -> IO (Either String Trace)
readLive session headerAddress stop rounds = runExceptT $ do
    descriptor <- ExceptT (readMemoryWords session headerAddress 8)
    header <- ExceptT (return (parseHeader (BL.toStrict (BB.toLazyByteString (foldMap BB.word32LE descriptor)))))
    let capacity = fromIntegral (headerItems header) :: Integer
        buffers = fromIntegral (descriptor !! 7) :: Integer
        bufferAt n = buffers + fromIntegral n * (8 + 8 * capacity)
        cores = [0 .. headerCores header - 1]
    let loop states = do
            stopping <- liftIO (readIORef stop)
            attempt <- liftIO (runExceptT
                (mapM (\(n, state) -> (,) n <$> ExceptT (retried (5 :: Int) (roundOf capacity (bufferAt n) state))) states))
            case attempt of
                Right states' -> do
                    liftIO (modifyIORef' rounds (+ 1))
                    if stopping then return states' else liftIO (threadDelay 20000) >> loop states'
                -- | A target that stops answering, as one that does not start again after its reboot, ends the reading with
                -- what was read, closed by a gap record of no items
                Left err ->
                    if any (\(_, (lastRead, _, _)) -> lastRead > 0) states
                        then return [ (n, (lastRead, out <> gap (0 :: Integer), lost)) | (n, (lastRead, out, lost)) <- states ]
                        else ExceptT (return (Left err))
    finals <- loop [ (n, (0, mempty, 0)) | n <- cores ]
    return (header, [ (BL.toStrict (BB.toLazyByteString out), lost) | (_, (_, out, lost)) <- finals ])

  where

    gap count = BB.word32LE gapKind <> BB.word32LE (fromIntegral count)

    -- | A round tried again after a tenth of a second when the debug port fails, as while GDB stops the target and
    -- dumps its memory through it at the end of the run; a round changes nothing until it succeeds
    retried attempts action = do
        answer <- action
        case answer of
            Left _ | attempts > 1 -> threadDelay 100000 >> retried (attempts - 1) action
            _ -> return answer

    -- | Reads the items written since the last round, in one block or two if they wrap, and drops those overwritten meanwhile.
    roundOf capacity buffer (lastRead, outBefore, lost) = runExceptT $ do
        headNow <- fromIntegral . head' <$> ExceptT (readMemoryWords session buffer 1)
        -- | A reboot starts the recorder again, and a gap record of no items marks it
        let restarted = headNow < lastRead
            out = outBefore <> (if restarted then gap (0 :: Integer) else mempty)
            fromStart = if restarted then 0 else lastRead
            skipped = max 0 (headNow - capacity - fromStart)
            from = fromStart + skipped
            count = headNow - from
            first = from `mod` capacity
            part1 = min count (capacity - first)
        values <- (++) <$> ExceptT (readMemoryWords session (buffer + 8 + 8 * first) (2 * fromIntegral part1))
                       <*> ExceptT (readMemoryWords session (buffer + 8) (2 * fromIntegral (count - part1)))
        after <- fromIntegral . head' <$> ExceptT (readMemoryWords session buffer 1)
        -- | The target may be writing the item numbered after into the slot of the item after - capacity
        let overwritten = max 0 (min count (after - capacity + 1 - from))
            kept = drop (2 * fromIntegral overwritten) values
            out' = out <> (if skipped > 0 then gap skipped else mempty) <> (if overwritten > 0 then gap overwritten else mempty)
                       <> foldMap BB.word32LE kept
        return (headNow, out', lost + skipped + overwritten)

    head' values = case values of
        v : _ -> v
        [] -> 0

-- | The probe of the trace of a run of the binary, and what gives, once the run has ended, the trace read while the
-- target ran or why it could not be read. The probe dumps the objects of the recorder at the end; with an XSDB command
-- server, it starts the reading when the binary starts and ends it, with a last round, while the target is stopped and
-- GDB still holds it, before GDB dumps its memory; at a reboot it waits for a whole round, since the recorder starts
-- again after it and the items not read by then are lost.
traceProbe :: Maybe (String, Int) -> FilePath -> IO (Probe, IO (Maybe (Either String Trace)))
traceProbe server binary = do
    stop <- newIORef False
    rounds <- newIORef 0
    reader <- newIORef Nothing
    let begin = maybe (return ()) (\(host, port) -> async (readFrom host port stop rounds) >>= writeIORef reader . Just) server
        end = writeIORef stop True >> readIORef reader >>= maybe (return ()) (void . waitCatch)
        -- | The round that runs when the target stops may have read its head before, so two rounds have to end
        drain = readIORef reader >>= maybe (return ()) (\r -> readIORef rounds >>= \seen -> awaitRound r (seen + 2) (250 :: Int))
        awaitRound r wanted attempts = do
            now <- readIORef rounds
            ended <- maybe False (const True) <$> poll r
            if now >= wanted || attempts <= 0 || ended then return ()
                else threadDelay 20000 >> awaitRound r wanted (attempts - 1)
        -- | A run that fails before its end leaves the reader running
        collect = writeIORef stop True >> readIORef reader >>= maybe (return Nothing) (fmap Just . wait)
    return (Probe [] traceObjects begin end drain, collect)

  where

    -- | Reads the trace from the address of the descriptor in the binary.
    readFrom host port stop rounds = do
        objects <- readObjects binary
        case objects >>= maybe (Left (binary ++ " has no termina__trace__header")) Right . M.lookup "termina__trace__header" of
            Left err -> return (Left err)
            Right address -> withXsdbSession host port $ \session -> runExceptT $ do
                ExceptT (attachReady session address)
                ExceptT (readLive session address stop rounds)

    -- | Attaches to the processor and reads the first word of the descriptor, every half second for up to 5 s while the
    -- debug port does not answer, as right after GDB loads the binary through it
    attachReady session address = retrying (10 :: Int)

      where

        retrying attempts = do
            answer <- probe session address
            case answer of
                Left _ | attempts > 1 -> threadDelay 500000 >> retrying (attempts - 1)
                _ -> return answer

    probe session address = runExceptT $ do
        ExceptT (attachToProcessor session)
        _ <- ExceptT (readMemoryWords session address 1)
        return ()

-- | How the trace of a run was read and the trace: the one read live, or the buffers dumped at the end, with a warning
-- when the reading live failed.
chosenTrace :: Maybe (Either String Trace) -> Dumped -> (String, Either String Trace, Maybe String)
chosenTrace live dumped = case live of
    Just (Right trace) -> ("live", Right trace, Nothing)
    Just (Left err) -> ("dump", dumped >>= traceOf,
        Just ("the trace could not be read live, and the buffers dumped at the end are kept: " ++ err))
    Nothing -> ("dump", dumped >>= traceOf, Nothing)

-- | The items read of a core, without its gap records.
itemsRead :: BS.ByteString -> Integer
itemsRead bytes = fromIntegral (length [ () | offset <- [0, 8 .. BS.length bytes - 8], word32At bytes offset /= gapKind ])

-- | The descriptor and the items of each core, from the objects dumped at the end of a run.
traceOf :: [(String, BS.ByteString)] -> Either String Trace
traceOf objects = do
    header <- maybe (Left "the descriptor of the trace was not dumped") parseHeader (lookup "termina__trace__header" objects)
    cores <- maybe (Left "the buffers of the trace were not dumped") (coreItems header) (lookup "termina__trace__buffers" objects)
    return (header, cores)

-- | Writes the folder of a run, with a .bin per core and run.json, and gives it with the items read and lost.
writeTraceRun :: FilePath -> String -> [Pair] -> String -> BS.ByteString -> [ModuleMap Value] -> TraceHeader -> [(BS.ByteString, Integer)]
    -> IO (FilePath, Integer, Integer)
writeTraceRun outputRoot runName fields terminaVersion binary maps header cores = do
    let folder = outputRoot </> "trace" </> "runs" </> map noColon runName
        files = [ ("core" ++ show n) <.> "bin" <.> "gz" | n <- [0 .. length cores - 1] ]
    createDirectoryIfMissing True folder
    mapM_ (\(file, (bytes, _)) -> BL.writeFile (folder </> file) (gzip (BL.fromStrict bytes))) (zip files cores)
    let result = object $ fields ++
            [ "termina" .= terminaVersion, "binary-sha256" .= sha256Hex (BL.fromStrict binary)
            , "frequency" .= headerFrequency header, "tick" .= headerTick header, "capacity" .= headerItems header
            , "cores" .= [ object [ "file" .= file, "sha256" .= sha256Hex (BL.fromStrict bytes)
                                  , "items" .= itemsRead bytes, "lost" .= lost ]
                         | (file, (bytes, lost)) <- zip files cores ]
            , "modules" .= [ object [ "module" .= mapModule m, "stamp" .= mapStamp m ] | m <- maps ] ]
        keys = ["kind", "test", "case", "platform", "reading", "termina", "termina-revision", "osal", "osal-revision", "binary-sha256", "started", "ended", "end", "reboots",
                "frequency", "tick", "capacity", "cores", "file", "sha256", "items", "lost", "modules", "module", "stamp"]
    BL.writeFile (folder </> "run.json") (encodePretty' defConfig { confCompare = keyOrder keys } result)
    return (folder, sum (map (itemsRead . fst) cores), sum (map snd cores))

  where

    noColon c = if c == ':' then '-' else c

-- | The run.json of the folder of a run and its trace, with the items of each core as they were kept.
readTraceRun :: FilePath -> IO (Either String (KM.KeyMap Value, Trace))
readTraceRun folder = do
    let file = folder </> "run.json"
    exists <- doesFileExist file
    if not exists then return (Left (file ++ " does not exist")) else do
        decoded <- eitherDecode . BL.fromStrict <$> BS.readFile file
        case decoded >>= parseEither described of
            Left err -> return (Left (file ++ ": " ++ err))
            Right (run, frequency, tick, capacity, cores) -> do
                missing <- filter (not . snd) <$> mapM (\(name, _) -> (,) name <$> doesFileExist (folder </> name)) cores
                case missing of
                    (name, _) : _ -> return (Left ((folder </> name) ++ " does not exist"))
                    [] -> do
                        items <- mapM (\(name, lost) -> do
                            bytes <- BL.toStrict . gunzip . BL.fromStrict <$> BS.readFile (folder </> name)
                            return (bytes, lost)) cores
                        return (Right (run, (TraceHeader (length cores) capacity frequency tick, items)))

  where

    described :: Value -> Parser (KM.KeyMap Value, Integer, Integer, Int, [(FilePath, Integer)])
    described = withObject "run" $ \o -> do
        frequency <- o .: "frequency"
        tick <- o .: "tick"
        capacity <- o .: "capacity"
        cores <- o .: "cores" >>= mapM (withObject "core" (\c -> (,) <$> c .: "file" <*> c .: "lost"))
        return (o, frequency, tick, capacity, cores)

-- | The points of the maps of the modules of a traced build, by their identifier.
tracePoints :: [ModuleMap Value] -> Either String (M.Map Word32 PointInfo)
tracePoints maps = M.fromList . concat <$> mapM pointsOf maps

  where

    pointsOf m = either (\err -> Left (mapModule m ++ ": " ++ err)) Right
        (parseEither (withObject "map" (\o -> o .: "points" >>= mapM point)) (mapBody m))

    point :: Value -> Parser (Word32, PointInfo)
    point = withObject "point" $ \o -> do
        pid <- o .: "id"
        kindName <- o .: "kind"
        kind <- maybe (fail ("the kind " ++ kindName ++ " is not one of a point")) return (lookup kindName kinds)
        start <- o .:? "start"
        position <- case start of
            Nothing -> return Nothing
            Just [line, column] -> return (Just (line, column))
            Just _ -> fail "the start of a point is not [line, column]"
        operation <- o .:? "operation"
        target <- o .:? "target"
        info <- PointInfo kind <$> o .: "class" <*> o .:? "member"
        return (pid, info position ((,) <$> operation <*> target))

    kinds =
        [ ("entry", Entry), ("exit", Exit), ("final-exit", FinalExit), ("branch", Branch), ("E0", E0), ("E1", E1), ("X1", X1), ("X0", X0)
        , ("reception", Reception), ("next-reception", NextReception), ("call-start", CallStart), ("call-end", CallEnd) ]

-- | Writes decoded.json in the folder of a run: the cost of a point, the activations discarded, the head and the tail of
-- the tick subtracted with their file, the dispatch of each port, and the costs of the platform seen in the run, the
-- head and the tail of the tick, the interrupt switch of each interrupt raised inside a procedure, the context switches
-- around a send and from an interrupt to the task it wakes, the reception of each event that a task finds in its queue,
-- the lock and the unlock of each procedure and each call to the platform, each with its samples and its worst, mean and
-- best values in seconds; and the times of the members by path.
writeDecoded :: FilePath -> DecodedTrace -> M.Map (String, String) MemberTimes -> IO FilePath
writeDecoded folder run members = do
    let byName f values = M.fromListWith (flip (++)) [ (k, [v]) | (k, v) <- map f values ]
        name (cls, member) = cls ++ "." ++ member
        stats = fmap statsValue . runStats run
        switches = [ key .= s | (key, values) <- [ ("in", switchesIn), ("out", switchesOut), ("from-irq", switchesFromIrq)
                                                   , ("from-tick", switchesFromTick), ("around", switchesAround) ]
                              , Just s <- [stats (values (runContextSwitches run))] ]
        windows = [ key .= s | (key, values) <- [ ("timer-to-task", windowsTimerToTask), ("interrupt-to-task", windowsInterruptToTask)
                                                  , ("timer-handler", windowsTimerHandler), ("interrupt-handler", windowsInterruptHandler)
                                                  , ("between-timers", windowsBetweenTimers) ]
                             , Just s <- [stats (values (runWindows run))] ]
        platformTimes = object $ concat
            [ [ "tick" .= s | Just s <- [stats (runTicks run)] ]
            , [ "isr-switch" .= s | Just s <- [stats (runIsrSwitches run)] ]
            , [ "context-switch" .= object switches | not (null switches) ]
            , [ "event-reception" .= s | Just s <- [stats (runEventReceptions run)] ]
            , [ "interrupt-windows" .= object windows | not (null windows) ]
            , [ "locks" .= M.mapMaybe (\ls -> both (stats (map fst ls)) (stats (map snd ls)))
                  (byName (\l -> (name (lockProcedure l), (lockCost l, unlockCost l))) (runLocks run)) ]
            , [ "calls" .= M.mapMaybe stats (byName (\c -> (callOperation c ++ " " ++ callTarget c, callCost c)) (runCalls run)) ] ]
        result = object $ concat
            [ [ "point" .= s | Just s <- [stats (runPointCosts run)] ]
            , [ "discarded" .= runDiscarded run ]
            , [ "tick-subtracted" .= object [ "seconds" .= s, "from" .= from ] | Just (from, s) <- [runTickSubtracted run] ]
            , [ "dispatches" .= M.mapMaybe stats (byName (\d -> (name (dispatchAction d), dispatchCost d)) (runDispatches run)) ]
            , [ "platform" .= platformTimes ]
            , [ "members" .= membersValue (runFrequency run) members ] ]
        file = folder </> "decoded.json"
        keys = ["point", "discarded", "tick-subtracted", "seconds", "from", "dispatches", "platform", "tick", "isr-switch", "context-switch", "event-reception", "interrupt-windows",
                "timer-to-task", "interrupt-to-task", "timer-handler", "interrupt-handler", "between-timers", "in", "out",
                "from-irq", "from-tick", "around", "locks", "lock", "unlock",
                "calls", "members", "hash", "paths", "samples", "worst", "mean", "best", "clean", "interrupts", "switches", "skipped",
                "unassigned"]
    BL.writeFile file (encodePretty' defConfig { confCompare = keyOrder keys } result)
    return file

  where

    both lock unlock = (\l u -> object ["lock" .= l, "unlock" .= u]) <$> lock <*> unlock

-- | What the decoder gives of a run: the cost of a point of each core, the head and the tail of each tick, the locks,
-- the calls to the platform, the dispatches, the activations discarded, the frequency of the counter, and the head and
-- the tail of the tick subtracted from each activation that a tick interrupts, with the file they come from.
data DecodedTrace = DecodedTrace {
    runPointCosts :: [Integer],
    runTicks :: [Integer],
    runIsrSwitches :: [Integer],
    runContextSwitches :: ContextSwitches,
    runEventReceptions :: [Integer],
    runWindows :: InterruptWindows,
    runLocks :: [LockSample],
    runCalls :: [CallSample],
    runDispatches :: [DispatchSample],
    runSamples :: [Sample],
    runDiscarded :: Int,
    runFrequency :: Integer,
    runTickSubtracted :: Maybe (FilePath, Double)
  }

-- | Decodes the trace of a run with the points of its build and the head and the tail of the tick in seconds, with the
-- file they come from.
decodeTrace :: M.Map Word32 PointInfo -> Maybe (FilePath, Double) -> Trace -> DecodedTrace
decodeTrace points tick (header, cores) =
    let tickCost = maybe 0 (\(_, s) -> floor (s * fromIntegral (headerFrequency header))) tick
        traces = [ (calibration items, items) | (bytes, _) <- cores, let items = timeline bytes ]
        decoded = [ (cost, decodeCore points cost tickCost items,
                     (tickHeadTail items, isrSwitches points cost items, contextSwitches points cost items,
                      eventReceptions points cost items))
                  | (cost, items) <- traces ]
        every f = concatMap (\(_, d, _) -> f d) decoded
        switches f = concat [ f s | (_, _, (_, _, s, _)) <- decoded ]
        windows f = concat [ f (interruptWindows points cost items) | (cost, items) <- traces ]
    in DecodedTrace [ c | (c, _, _) <- decoded ] (concat [ t | (_, _, (t, _, _, _)) <- decoded ])
                  (concat [ i | (_, _, (_, i, _, _)) <- decoded ])
                  (ContextSwitches (switches switchesIn) (switches switchesOut) (switches switchesFromIrq)
                                   (switches switchesFromTick) (switches switchesAround))
                  (concat [ r | (_, _, (_, _, _, r)) <- decoded ])
                  (InterruptWindows (windows windowsTimerToTask) (windows windowsInterruptToTask) (windows windowsTimerHandler)
                                    (windows windowsInterruptHandler) (windows windowsBetweenTimers))
                  (every decodedLocks) (every decodedCalls) (every decodedDispatches) (every decodedSamples)
                  (sum [ decodedDiscarded d | (_, d, _) <- decoded ]) (headerFrequency header) tick

-- | The head and the tail of the tick of a platform, the best value of the first of the files of its timing that has
-- one, with the file: the best, since taking more than happened from each activation would make its time optimistic.
platformTick :: [FilePath] -> IO (Maybe (FilePath, Double))
platformTick files = case files of
    [] -> return Nothing
    file : rest -> do
        exists <- doesFileExist file
        value <- if exists then either (const Nothing) bestTick . eitherDecode . BL.fromStrict <$> BS.readFile file else return Nothing
        maybe (platformTick rest) (return . Just . (,) file) value

  where

    bestTick v = case v of
        Object o -> case KM.lookup "values" o >>= field "tick" >>= field "best" of
            Just (Number n) -> Just (realToFrac n)
            _ -> Nothing
        _ -> Nothing

    field key v = case v of
        Object o -> KM.lookup key o
        _ -> Nothing

-- | The samples, the worst, the mean and the best of some values in cycles, in seconds.
data Stats = Stats { statsSamples :: Int, statsWorst :: Double, statsMean :: Double, statsBest :: Double }

runStats :: DecodedTrace -> [Integer] -> Maybe Stats
runStats run values = case values of
    [] -> Nothing
    _ -> Just (Stats (length values) (seconds (maximum values)) (seconds (sum values) / fromIntegral (length values))
                     (seconds (minimum values)))

  where

    seconds :: Integer -> Double
    seconds cycles = fromIntegral cycles / fromIntegral (runFrequency run)

statsValue :: Stats -> Value
statsValue s = object [ "samples" .= statsSamples s, "worst" .= statsWorst s, "mean" .= statsMean s, "best" .= statsBest s ]

-- | The values of a run for the times of the platform that its test measures, by their names in the file of the timing
-- of the platform: a lock gives its lock and its unlock.
platformValues :: DecodedTrace -> PlatformCost -> [(String, [Integer])]
platformValues run cost = case cost of
    CostTick -> [(platformCostName cost, runTicks run)]
    CostIsrSwitch -> [(platformCostName cost, runIsrSwitches run)]
    CostEventReception -> [(platformCostName cost, runEventReceptions run)]
    CostTimerToTask -> [(platformCostName cost, windowsTimerToTask (runWindows run))]
    CostInterruptToTask -> [(platformCostName cost, windowsInterruptToTask (runWindows run))]
    CostContextSwitch ->
        let s = runContextSwitches run in [(platformCostName cost, switchesIn s ++ switchesOut s ++ switchesFromIrq s ++ switchesFromTick s)]
    CostLock kind -> [ (platformCostName cost, map lockCost (runLocks run))
                     , ("un" ++ platformCostName (CostLock kind), map unlockCost (runLocks run)) ]
    CostAlloc _ -> [(platformCostName cost, [ callCost c | c <- runCalls run, callOperation c == "alloc" ])]
    CostFree _ -> [(platformCostName cost, [ callCost c | c <- runCalls run, callOperation c == "free" ])]
    CostSystemCall call ->
        [(platformCostName cost, [ callCost c | c <- runCalls run, callOperation c == "syscall", callTarget c == call ])]

-- | Merges the times of the platform that a run measures into the file of the timing of the platform of the project,
-- value by value: with the same versions of termina and of the OSAL, the values of both runs are combined; otherwise the
-- new value wins. Gives the times that the run did not give.
mergePlatformTiming :: FilePath -> String -> String -> String -> String -> [PlatformCost] -> DecodedTrace -> IO [PlatformCost]
mergePlatformTiming file plt terminaVer osalVer runName costs run = do
    exists <- doesFileExist file
    -- | Read whole before the file is written again
    stored <- if exists then either (const KM.empty) storedValues . eitherDecode . BL.fromStrict <$> BS.readFile file else return KM.empty
    let measured = [ (costKey, s) | cost <- costs, (costKey, values) <- platformValues run cost, Just s <- [runStats run values] ]
        merged = foldl' merge stored measured
        missing = [ cost | cost <- costs, null [ () | (_, values) <- platformValues run cost, not (null values) ] ]
        result = object [ "format" .= (1 :: Int), "platform" .= plt, "values" .= merged ]
        keys = ["format", "platform", "values", "samples", "worst", "mean", "best", "termina", "osal", "run"]
    createDirectoryIfMissing True (takeDirectory file)
    BL.writeFile file (encodePretty' defConfig { confCompare = keyOrder keys } result)
    return missing

  where

    storedValues v = case v of
        Object o -> case KM.lookup "values" o of
            Just (Object c) -> c
            _ -> KM.empty
        _ -> KM.empty

    entry s worstRun = object [ "samples" .= statsSamples s, "worst" .= statsWorst s, "mean" .= statsMean s, "best" .= statsBest s
                              , "termina" .= terminaVer, "osal" .= osalVer, "run" .= worstRun ]

    -- | With the same versions the worst is the greatest, with its run, the best the least, and the samples and the
    -- mean are those of all the runs; otherwise the new value replaces the stored one
    merge acc (costKey, s) =
        let key = K.fromString costKey
            stored = case KM.lookup key acc of
                Just (Object old) | KM.lookup "termina" old == Just (String (T.pack terminaVer))
                                    && KM.lookup "osal" old == Just (String (T.pack osalVer)) ->
                    (,) <$> (Stats <$> (KM.lookup "samples" old >>= numberOf >>= Just . round) <*> (KM.lookup "worst" old >>= numberOf)
                                   <*> (KM.lookup "mean" old >>= numberOf) <*> (KM.lookup "best" old >>= numberOf))
                        <*> (case KM.lookup "run" old of
                                Just (String r) -> Just (T.unpack r)
                                _ -> Nothing)
                _ -> Nothing
            merged = case stored of
                Just (old, oldRun) ->
                    let samples = statsSamples old + statsSamples s
                        mean = (statsMean old * fromIntegral (statsSamples old) + statsMean s * fromIntegral (statsSamples s))
                            / fromIntegral samples
                        newer = statsWorst s > statsWorst old
                    in entry (Stats samples (max (statsWorst old) (statsWorst s)) mean (min (statsBest old) (statsBest s)))
                             (if newer then runName else oldRun)
                Nothing -> entry s runName
        in KM.insert key merged acc

    numberOf v = case v of
        Number n -> Just (realToFrac n :: Double)
        _ -> Nothing
