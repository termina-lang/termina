-- | The record that the runtime of a test writes: a header and records packed
-- one after another, decoded with the byte order and the sizes of the platform.
module Runner.Record (
    Layout(..), platformLayout,
    Header(..), Record(..), Check(..), Values(..), ExceptionInfo(..),
    headerSize, decodeHeader, decodeRecords, relocate
) where

import Configuration.Platform (Platform(..), usizeWidth)

import Data.Bits (shiftL, (.|.), testBit)
import qualified Data.ByteString as BS
import Data.Word (Word8)

-- | Byte order and sizes of usize and of a pointer, in bytes
data Layout = Layout {
    layoutLittleEndian :: Bool,
    layoutUsize :: Int,
    layoutPointer :: Int
  } deriving (Eq, Show)

-- | The SPARC of the LEON3 is big-endian, the ARM cores and the posix hosts little-endian
platformLayout :: Platform -> Layout
platformLayout plt =
    let bytes = fromIntegral (usizeWidth plt) `div` 8 in
    case plt of
        RTEMS5LEON3SFNEXYSA7 -> Layout False bytes bytes
        _ -> Layout True bytes bytes

data Header = Header {
    headerMagic :: BS.ByteString,
    headerVersion :: Integer,
    headerFlags :: Integer,
    headerStamp :: Integer,
    headerCapacity :: Integer,
    headerWriteOffset :: Integer,
    headerSelectedCase :: Integer,
    headerCasesEnded :: Integer,
    headerChecksFailed :: Integer,
    headerChecksPassed :: Integer,
    headerLastStep :: Integer,
    headerAnchor :: Integer
  } deriving (Eq, Show)

-- | A failed check: the last step, the return address, the index of a
-- check_eq_*_at and the values obtained and expected
data Check = Check {
    checkStep :: Integer,
    checkWhere :: Integer,
    checkIndex :: Maybe Integer,
    checkValues :: Maybe Values
  } deriving (Eq, Show)

-- | Two integers, already signed if the type is, or two TimeVal as seconds and microseconds
data Values =
    Scalars Integer Integer
    | TimeVals (Integer, Integer) (Integer, Integer)
  deriving (Eq, Show)

-- | A variant of Exception with the name and the value of each of its fields
data ExceptionInfo = ExceptionInfo {
    exceptionTask :: Integer,
    exceptionVariant :: String,
    exceptionFields :: [(String, Integer)]
  } deriving (Eq, Show)

data Record =
    CaseBegin Integer
    | CaseEnd Integer -- ^ checks run by the case
    | Finish
    | End
    | Exception ExceptionInfo
    | Failure String Check -- ^ the procedure that failed
    | Elapsed Check -- ^ a measurement of check_elapsed, without verdict
  deriving (Eq, Show)

-- | Subtracts the load offset from the addresses of the code in a record
relocate :: Integer -> Record -> Record
relocate offset record =
    case record of
        Failure procedure check -> Failure procedure check { checkWhere = checkWhere check - offset }
        Elapsed check -> Elapsed check { checkWhere = checkWhere check - offset }
        Exception info -> Exception info { exceptionFields = map field (exceptionFields info) }
        _ -> record

  where

    field (name, value) =
        if name == "address" && value /= 0 then (name, value - offset) else (name, value)

-- | The size of the header, with the padding of termina__test__header_t
headerSize :: Layout -> Int
headerSize layout =
    let afterCounters = alignTo (layoutUsize layout) countersEnd
        size = afterCounters + layoutUsize layout + layoutPointer layout
    in alignTo (maximum [4, layoutUsize layout, layoutPointer layout]) size

-- | The end of the counters: the magic, version, flags and seven fields of 32 bits
countersEnd :: Int
countersEnd = 8 + 2 + 2 + 7 * 4

alignTo :: Int -> Int -> Int
alignTo n x = ((x + n - 1) `div` n) * n

-- | Reads an unsigned integer of the given number of bytes at an offset
readUnsigned :: Layout -> BS.ByteString -> Int -> Int -> Integer
readUnsigned layout bytes offset size =
    let field = BS.unpack (BS.take size (BS.drop offset bytes))
        ordered = if layoutLittleEndian layout then reverse field else field
    in foldl (\acc b -> (acc `shiftL` 8) .|. toInteger b) 0 ordered

-- | Reads a signed integer of the given number of bytes in two's complement
readSigned :: Layout -> BS.ByteString -> Int -> Int -> Integer
readSigned layout bytes offset size =
    let value = readUnsigned layout bytes offset size in
    if testBit value (8 * size - 1) then value - 2 ^ (8 * size) else value

decodeHeader :: Layout -> BS.ByteString -> Either String Header
decodeHeader layout bytes =
    if BS.length bytes < headerSize layout then
        Left "the record is shorter than its header"
    else
        let u32 offset = readUnsigned layout bytes offset 4
            stepOffset = alignTo (layoutUsize layout) countersEnd
        in Right Header {
            headerMagic = BS.take 8 bytes,
            headerVersion = readUnsigned layout bytes 8 2,
            headerFlags = readUnsigned layout bytes 10 2,
            headerStamp = u32 12,
            headerCapacity = u32 16,
            headerWriteOffset = u32 20,
            headerSelectedCase = u32 24,
            headerCasesEnded = u32 28,
            headerChecksFailed = u32 32,
            headerChecksPassed = readUnsigned layout bytes 36 4,
            headerLastStep = readUnsigned layout bytes stepOffset (layoutUsize layout),
            headerAnchor = readUnsigned layout bytes (stepOffset + layoutUsize layout) (layoutPointer layout)
        }

-- | The procedure of each tag of a failure, the size of its values, whether
-- they are signed and whether an index precedes them. The check_eq take tags
-- 7 to 17 and their _at variants 21 to 31, in the same order.
failureOf :: Layout -> Word8 -> Maybe (String, Int, Bool, Bool)
failureOf layout tag =
    case tag of
        6 -> Just ("check", 0, False, False)
        18 -> Just ("check_elapsed", 8, False, False)
        19 -> Just ("fail", 0, False, False)
        _ ->
            if tag >= 7 && tag < 7 + checkEqCount then checkEq "" (tag - 7) False
            else if tag >= 21 && tag < 21 + checkEqCount then checkEq "_at" (tag - 21) True
            else Nothing

  where

    checkEqTypes =
        [ ("u8", 1, False), ("u16", 2, False), ("u32", 4, False), ("u64", 8, False)
        , ("i8", 1, True), ("i16", 2, True), ("i32", 4, True), ("i64", 8, True)
        , ("usize", layoutUsize layout, False), ("bool", 1, False), ("char", 1, False) ]
    checkEqCount = fromIntegral (length checkEqTypes)
    checkEq suffix n indexed =
        case drop (fromIntegral n) checkEqTypes of
            (name, size, signed) : _ -> Just ("check_eq_" ++ name ++ suffix, size, signed, indexed)
            [] -> Nothing

-- | The variants of Exception in the order of prelude.h, with the name, the size and the sign of each field
exceptionVariants :: Layout -> [(String, [(String, Int, Bool)])]
exceptionVariants layout =
    let usize = layoutUsize layout in [
        ("EMsgQueueSendError", [("address", usize, False), ("queue", usize, False), ("error", 4, True)]),
        ("EMsgQueueRecvError", [("queue", usize, False), ("error", 4, True)]),
        ("EArrayIndexOutOfBounds", [("address", usize, False), ("size", usize, False), ("index", usize, False)]),
        ("EArraySliceOutOfBounds", [("address", usize, False), ("size", usize, False), ("upper", usize, False)]),
        ("EArraySliceNegativeRange", [("address", usize, False), ("lower", usize, False), ("upper", usize, False)]),
        ("EArraySliceInvalidRange", [("address", usize, False), ("expected", usize, False), ("lower", usize, False), ("upper", usize, False)]),
        ("EShiftAmountOutOfBounds", [("address", usize, False), ("width", usize, False), ("amount", usize, False)]),
        ("EArithmeticOverflow", [("address", usize, False)]),
        ("EDivisionByZero", [("address", usize, False)]),
        ("ERuntimeFailure", [("address", usize, False), ("operation", 4, False), ("error", 4, True)]),
        ("EProcessorFault", [("exception", 4, False), ("status", 4, False), ("address", usize, False), ("fault_address", usize, False)]),
        ("EKernelFailure", [("source", 4, False), ("code", usize, False)]),
        ("EStackOverflow", [("task", usize, False)])
    ]

-- | The records of an area, in order; a record that does not fit in it is an error
decodeRecords :: Layout -> BS.ByteString -> Either String [Record]
decodeRecords layout area = go 0

  where

    total = BS.length area
    usize = layoutUsize layout
    pointer = layoutPointer layout

    need offset size continue =
        if offset + size <= total then continue
        else Left ("the record at byte " ++ show (offset - 1) ++ " is cut")

    go offset =
        if offset >= total then Right []
        else
            let tag = BS.index area offset
                next = offset + 1
            in case tag of
                1 -> need next 2 $ (CaseBegin (readUnsigned layout area next 2) :) <$> go (next + 2)
                2 -> need next usize $ (CaseEnd (readUnsigned layout area next usize) :) <$> go (next + usize)
                3 -> (Finish :) <$> go next
                4 -> (End :) <$> go next
                5 -> exception next
                20 -> check next 8 False False Elapsed
                _ -> case failureOf layout tag of
                    Just (procedure, size, signed, indexed) -> check next size signed indexed (Failure procedure)
                    Nothing -> Left ("unknown tag " ++ show tag ++ " at byte " ++ show offset)

    readValue signed at size =
        if signed then readSigned layout area at size else readUnsigned layout area at size

    timeVal at = (readUnsigned layout area at 4, readUnsigned layout area (at + 4) 4)

    -- | check_elapsed and ELAPSED carry two TimeVal, the rest two integers of the size of the type
    valuesOf tag at size signed =
        if size == 0 then Nothing
        else if tag == 18 || tag == 20 then Just (TimeVals (timeVal at) (timeVal (at + size)))
        else Just (Scalars (readValue signed at size) (readValue signed (at + size) size))

    check offset size signed indexed build =
        let indexAt = offset + usize + pointer
            valuesAt = if indexed then indexAt + usize else indexAt
            tag = BS.index area (offset - 1)
            index = if indexed then Just (readUnsigned layout area indexAt usize) else Nothing
            values = valuesOf tag valuesAt size signed
            record = build (Check (readUnsigned layout area offset usize) (readUnsigned layout area (offset + usize) pointer) index values)
        in need offset (valuesAt - offset + 2 * size) ((record :) <$> go (valuesAt + 2 * size))

    exception offset =
        need offset (usize + 1) $
            let task = readUnsigned layout area offset usize
                variant = fromIntegral (BS.index area (offset + usize)) :: Int
                fieldsAt = offset + usize + 1
                variants = exceptionVariants layout
            in if variant < length variants then
                let (name, fields) = variants !! variant
                    sizes = [ size | (_, size, _) <- fields ]
                    offsets = scanl (+) fieldsAt sizes
                    values = [ (field, readValue signed at size) | ((field, size, signed), at) <- zip fields offsets ]
                in need fieldsAt (sum sizes) ((Exception (ExceptionInfo task name values) :) <$> go (fieldsAt + sum sizes))
            else Left ("unknown variant " ++ show variant ++ " of Exception at byte " ++ show (offset - 1))
