{-# LANGUAGE OverloadedStrings #-}

-- | The descriptor and the buffers of the trace as dumped from the target.
module Runner.TraceSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Word (Word32)
import Runner.Trace
import Test.Hspec

bytesOf :: BB.Builder -> BS.ByteString
bytesOf = BL.toStrict . BB.toLazyByteString

-- | A descriptor of the given cores and capacity, with a pointer after the tick.
descriptor :: Word32 -> Word32 -> BS.ByteString
descriptor cores capacity = bytesOf $
    BB.byteString "TRMTRACE" <> foldMap BB.word32LE [1, cores, capacity, 325000000, 10000, 0] <> BB.word64LE 0

-- | The buffer of a core: its head, the reserved word and the ring, item i with stamp i and data 100 + i.
buffer :: Word32 -> [Word32] -> BS.ByteString
buffer headCount ring = bytesOf $
    BB.word32LE headCount <> BB.word32LE 0 <> foldMap (\i -> BB.word32LE i <> BB.word32LE (100 + i)) ring

-- | The items of the given stamps, as the reader writes them.
items :: [Word32] -> BS.ByteString
items stamps = bytesOf (foldMap (\i -> BB.word32LE i <> BB.word32LE (100 + i)) stamps)

spec :: Spec
spec = do
  describe "parseHeader" $ do
    it "reads the cores, the capacity, the frequency and the tick" $
      parseHeader (descriptor 2 4) `shouldBe` Right (TraceHeader 2 4 325000000 10000)
    it "rejects a descriptor that the recorder did not write" $
      parseHeader (BS.replicate 40 0) `shouldSatisfy` either (const True) (const False)

  describe "coreItems" $ do
    let header = TraceHeader 1 4 325000000 10000
    it "gives the items written in order when the ring did not wrap" $
      coreItems header (buffer 3 [0, 1, 2, 0]) `shouldBe` Right [(items [0, 1, 2], 0)]
    it "starts at the oldest item and puts a gap record first when the ring wrapped" $
      -- six items in a ring of four: the slots hold 4, 5, 2, 3, and 0 and 1 were lost
      coreItems header (buffer 6 [4, 5, 2, 3]) `shouldBe`
        Right [(bytesOf (BB.word32LE 15 <> BB.word32LE 2) <> items [2, 3, 4, 5], 2)]
    it "gives nothing when nothing was written" $
      coreItems header (buffer 0 [0, 0, 0, 0]) `shouldBe` Right [(BS.empty, 0)]
    it "splits the buffers of several cores" $
      coreItems (TraceHeader 2 4 325000000 10000) (buffer 1 [7, 0, 0, 0] <> buffer 2 [8, 9, 0, 0])
        `shouldBe` Right [(items [7], 0), (items [8, 9], 0)]
    it "rejects buffers of another size than the descriptor gives" $
      coreItems header (buffer 1 [0, 0]) `shouldSatisfy` either (const True) (const False)
    it "keeps the trace read live though the dump at the end failed" $
      chosenTrace (Just (Right (header, [(items [1], 0)]))) (Left "no memory") `shouldBe` ("live", Right (header, [(items [1], 0)]), Nothing)
    it "gives why the dump at the end failed when no trace was read live" $
      chosenTrace Nothing (Left "the objects could not be dumped") `shouldBe` ("dump", Left "the objects could not be dumped", Nothing)
    it "counts the items read without the gap records" $
      itemsRead (bytesOf (BB.word32LE 15 <> BB.word32LE 2) <> items [2, 3] <> bytesOf (BB.word32LE 15 <> BB.word32LE 1) <> items [5]) `shouldBe` 3
