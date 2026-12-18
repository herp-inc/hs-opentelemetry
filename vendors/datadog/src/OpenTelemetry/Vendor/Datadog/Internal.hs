module OpenTelemetry.Vendor.Datadog.Internal (indexByteStringNbo) where

import Data.Bits (Bits (shift))
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Word (Word64, Word8)


-- | Read 'ByteString' to 'Word64' with network-byte-order.
indexByteStringNbo
  :: ByteString
  -> Int
  -- ^ Offset in 'Word64'-size unit
  -> Word64
indexByteStringNbo bs offset =
  loop 0 0
  where
    loop 8 acc = acc
    loop n acc = loop (n + 1) $ shift acc 8 + word8ToWord64 (B.index bs $ 8 * offset + n)


word8ToWord64 :: Word8 -> Word64
word8ToWord64 = fromIntegral
