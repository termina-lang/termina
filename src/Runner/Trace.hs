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
    withLiveTrace,
    chosenTrace,
    writeTraceRun,
    tracePoints,
    writeCosts
) where

import Data.Aeson (Value, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), (<.>))

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (async, wait)
import Control.Monad.Except (ExceptT(..), runExceptT)
import Control.Monad.IO.Class (liftIO)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Map.Strict as M

import Runner.Elf (readObjects)
import Runner.TraceDecode
import Runner.Xsdb (XsdbSession, attachToProcessor, readMemoryWords, withXsdbSession)
import Utils.Compression (gzip)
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

-- | Reads the trace while the target runs, from the address of the descriptor, in rounds until the flag is set and once more.
readLive :: XsdbSession -> Integer -> IORef Bool -> IO (Either String Trace)
readLive session headerAddress stop = runExceptT $ do
    descriptor <- ExceptT (readMemoryWords session headerAddress 8)
    header <- ExceptT (return (parseHeader (BL.toStrict (BB.toLazyByteString (foldMap BB.word32LE descriptor)))))
    let capacity = fromIntegral (headerItems header) :: Integer
        buffers = fromIntegral (descriptor !! 7) :: Integer
        bufferAt n = buffers + fromIntegral n * (8 + 8 * capacity)
        cores = [0 .. headerCores header - 1]
    let loop states = do
            stopping <- liftIO (readIORef stop)
            states' <- mapM (\(n, state) -> (,) n <$> ExceptT (roundOf capacity (bufferAt n) state)) states
            if stopping then return states' else liftIO (threadDelay 20000) >> loop states'
    finals <- loop [ (n, (0, mempty, 0)) | n <- cores ]
    return (header, [ (BL.toStrict (BB.toLazyByteString out), lost) | (_, (_, out, lost)) <- finals ])

  where

    gap count = BB.word32LE gapKind <> BB.word32LE (fromIntegral count)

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

-- | Runs the action with the start of the reading of the trace of the binary while the target runs, through the XSDB
-- command server when one is given, and gives its result with the trace read or why it could not be read.
withLiveTrace :: Maybe (String, Int) -> FilePath -> (IO () -> IO a) -> IO (a, Maybe (Either String Trace))
withLiveTrace server binary action = do
    stop <- newIORef False
    reader <- newIORef Nothing
    result <- action (maybe (return ()) (\(host, port) -> async (readFrom host port stop) >>= writeIORef reader . Just) server)
    writeIORef stop True
    live <- readIORef reader >>= maybe (return Nothing) (fmap Just . wait)
    return (result, live)

  where

    -- | Reads the trace from the address of the descriptor in the binary.
    readFrom host port stop = do
        objects <- readObjects binary
        case objects >>= maybe (Left (binary ++ " has no termina__trace__header")) Right . M.lookup "termina__trace__header" of
            Left err -> return (Left err)
            Right address -> withXsdbSession host port $ \session -> runExceptT $ do
                ExceptT (attachToProcessor session)
                ExceptT (readLive session address stop)

-- | How the trace of a run was read and the trace: the one read live, or the buffers dumped at the end, with a warning
-- when the reading live failed.
chosenTrace :: Maybe (Either String Trace) -> [(String, BS.ByteString)] -> (String, Either String Trace, Maybe String)
chosenTrace live dumped = case live of
    Just (Right trace) -> ("live", Right trace, Nothing)
    Just (Left err) -> ("dump", traceOf dumped,
        Just ("the trace could not be read live, and the buffers dumped at the end are kept: " ++ err))
    Nothing -> ("dump", traceOf dumped, Nothing)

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
        [ ("entry", Entry), ("exit", Exit), ("branch", Branch), ("E0", E0), ("E1", E1), ("X1", X1), ("X0", X0)
        , ("reception", Reception), ("next-reception", NextReception), ("call-start", CallStart), ("call-end", CallEnd) ]

-- | Decodes the trace of a run with the points of its build, and writes costs.json in the folder of the run: the cost
-- of a point, the head and the tail of the tick, the lock and the unlock of each procedure, the dispatch of each port
-- and each call to the platform, each with its samples and its worst, mean and best values in seconds.
writeCosts :: FilePath -> M.Map Word32 PointInfo -> Trace -> IO FilePath
writeCosts folder points (header, cores) = do
    let decoded = [ (cost, decodeCore points cost items, tickHeadTail items)
                  | (bytes, _) <- cores, let items = timeline bytes, let cost = calibration items ]
        everyDecoded f = concatMap (\(_, d, _) -> f d) decoded
        byName f values = M.fromListWith (flip (++)) [ (k, [v]) | (k, v) <- map f values ]
        name (cls, member) = cls ++ "." ++ member
        costs = object $ concat
            [ [ "point" .= s | Just s <- [stats [ c | (c, _, _) <- decoded ]] ]
            , [ "tick" .= s | Just s <- [stats (concat [ t | (_, _, t) <- decoded ])] ]
            , [ "locks" .= M.mapMaybe (\ls -> both (stats (map fst ls)) (stats (map snd ls)))
                  (byName (\l -> (name (lockProcedure l), (lockCost l, unlockCost l))) (everyDecoded decodedLocks)) ]
            , [ "dispatches" .= M.mapMaybe stats (byName (\d -> (name (dispatchAction d), dispatchCost d)) (everyDecoded decodedDispatches)) ]
            , [ "calls" .= M.mapMaybe stats (byName (\c -> (callOperation c ++ " " ++ callTarget c, callCost c)) (everyDecoded decodedCalls)) ]
            , [ "discarded" .= sum [ decodedDiscarded d | (_, d, _) <- decoded ] ] ]
        file = folder </> "costs.json"
        keys = ["point", "tick", "locks", "lock", "unlock", "dispatches", "calls", "discarded", "samples", "worst", "mean", "best"]
    BL.writeFile file (encodePretty' defConfig { confCompare = keyOrder keys } costs)
    return file

  where

    seconds :: Integer -> Double
    seconds cycles = fromIntegral cycles / fromIntegral (headerFrequency header)

    stats values = case values of
        [] -> Nothing
        _ -> Just (object [ "samples" .= length values, "worst" .= seconds (maximum values)
                          , "mean" .= (seconds (sum values) / fromIntegral (length values)), "best" .= seconds (minimum values) ])

    both lock unlock = (\l u -> object ["lock" .= l, "unlock" .= u]) <$> lock <*> unlock
