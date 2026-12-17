{-# LANGUAGE OverloadedStrings #-}

-- | The trace of a run: the descriptor and the buffers of the recorder of the
-- OSAL as read from the target, and the folder of each run in
-- output/trace/runs with the items of each core and the JSON of the run.
module Runner.Trace (
    traceObjects,
    TraceHeader(..),
    parseHeader,
    coreItems,
    itemsRead,
    traceOf,
    writeTraceRun
) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson.Types (Pair)
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import Data.Bits (shiftL, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word32)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>), (<.>))

import Utils.Hash (sha256Hex)
import Utils.InstrumentationMap (ModuleMap(..))

-- | The descriptor and the buffers of the recorder, by their symbols
traceObjects :: [String]
traceObjects = ["termina__trace__header", "termina__trace__buffers"]

-- | The fields of the descriptor that the reader needs
data TraceHeader = TraceHeader {
    headerCores :: Int,
    headerItems :: Int,
    headerFrequency :: Integer,
    headerTick :: Integer
  } deriving (Eq, Show)

-- | The kind of the record that marks the items lost before the next one
gapKind :: Word32
gapKind = 15

-- | The word in little endian at the given offset
word32At :: BS.ByteString -> Int -> Word32
word32At bytes offset =
    foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bytes (offset + i))) 0 [0 .. 3]

-- | The descriptor: the magic, then the version, the cores, the capacity, the frequency and the tick
parseHeader :: BS.ByteString -> Either String TraceHeader
parseHeader bytes
    | BS.length bytes < 28 = Left "the descriptor of the trace is too short"
    | BS.take 8 bytes /= "TRMTRACE" = Left "the descriptor of the trace has no magic: the recorder did not start"
    | word32At bytes 8 /= 1 = Left ("the version " ++ show (word32At bytes 8) ++ " of the descriptor of the trace is not supported")
    | otherwise = Right (TraceHeader (fromIntegral (word32At bytes 12)) (fromIntegral (word32At bytes 16))
        (fromIntegral (word32At bytes 20)) (fromIntegral (word32At bytes 24)))

-- | The items of each core in the order they were written, preceded by a gap
-- record when the ring overwrote older ones, and the number of items lost.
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

-- | The items read of a core, without its gap record.
itemsRead :: (BS.ByteString, Integer) -> Integer
itemsRead (bytes, lost) = fromIntegral (BS.length bytes `div` 8) - (if lost > 0 then 1 else 0)

-- | The descriptor and the items of each core, from the objects dumped at the end of a run
traceOf :: [(String, BS.ByteString)] -> Either String (TraceHeader, [(BS.ByteString, Integer)])
traceOf objects = do
    header <- maybe (Left "the descriptor of the trace was not dumped") parseHeader (lookup "termina__trace__header" objects)
    cores <- maybe (Left "the buffers of the trace were not dumped") (coreItems header) (lookup "termina__trace__buffers" objects)
    return (header, cores)

-- | Writes the folder of a run under the output, named after it without colons, with a .bin per core and run.json,
-- given the fields that tell the run, the version of termina, the binary, the maps and the objects dumped at its end
writeTraceRun :: FilePath -> String -> [Pair] -> String -> BS.ByteString -> [ModuleMap Value] -> [(String, BS.ByteString)]
    -> IO (Either String (FilePath, Integer, Integer))
writeTraceRun outputRoot runName fields terminaVersion binary maps objects =
    case traceOf objects of
        Left err -> return (Left err)
        Right (header, cores) -> do
            let folder = outputRoot </> "trace" </> "runs" </> map noColon runName
                files = [ ("core" ++ show n) <.> "bin" | n <- [0 .. length cores - 1] ]
            createDirectoryIfMissing True folder
            mapM_ (\(file, (bytes, _)) -> BS.writeFile (folder </> file) bytes) (zip files cores)
            let result = object $ fields ++
                    [ "termina" .= terminaVersion, "binary-sha256" .= sha256Hex (BL.fromStrict binary)
                    , "frequency" .= headerFrequency header, "tick" .= headerTick header, "capacity" .= headerItems header
                    , "cores" .= [ object [ "file" .= file, "sha256" .= sha256Hex (BL.fromStrict bytes)
                                          , "items" .= itemsRead (bytes, lost), "lost" .= lost ]
                                 | (file, (bytes, lost)) <- zip files cores ]
                    , "modules" .= [ object [ "module" .= mapModule m, "stamp" .= mapStamp m ] | m <- maps ] ]
                keys = ["kind", "test", "case", "platform", "termina", "binary-sha256", "started", "ended", "end", "reboots",
                        "frequency", "tick", "capacity", "cores", "file", "sha256", "items", "lost", "modules", "module", "stamp"]
            BL.writeFile (folder </> "run.json") (encodePretty' defConfig { confCompare = keyOrder keys } result)
            return (Right (folder, sum (map itemsRead cores), sum (map snd cores)))

  where

    noColon c = if c == ':' then '-' else c
