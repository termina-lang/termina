-- | The compression of the files that termina keeps or delivers.
module Utils.Compression (
    gzip,
    gunzip
) where

import qualified Codec.Compression.GZip as GZip
import qualified Data.ByteString.Lazy as BL

-- | The bytes in gzip, at the best compression.
gzip :: BL.ByteString -> BL.ByteString
gzip = GZip.compressWith GZip.defaultCompressParams { GZip.compressLevel = GZip.bestCompression }

-- | The bytes that some bytes in gzip hold.
gunzip :: BL.ByteString -> BL.ByteString
gunzip = GZip.decompress
