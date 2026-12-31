-- | Identifiers that sort by the moment when they were made, as RFC 9562 defines in
-- version 7: a database index grows at its end.
module FinTrack.Service.Identifier
  ( new
  , at
  )
where

import Crypto.Random (getRandomBytes)
import Data.Bits (complement, shiftL, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import Data.Word (Word64)

-- | Makes an identifier.
new :: IO UUID
new = do
  now <- getPOSIXTime
  at (truncate (now * 1000)) <$> getRandomBytes randomLength

-- | How many random bytes an identifier uses.
randomLength :: Int
randomLength = 10

-- | The identifier of a moment.
at
  :: Word64
  -- ^ milliseconds since 1970
  -> ByteString
  -- ^ ten random bytes
  -> UUID
at milliseconds random = Uuid.fromWords64 high low
 where
  (beforeVariant, afterVariant) = Bytes.splitAt 2 (Bytes.take randomLength random)
  high = milliseconds `shiftL` 16 .|. version .|. (number beforeVariant .&. 0x0FFF)
  low = variant .|. (number afterVariant .&. complement (0b11 `shiftL` 62))
  version = 7 `shiftL` 12
  variant = 0b10 `shiftL` 62
  number = Bytes.foldl' (\total byte -> total `shiftL` 8 .|. fromIntegral byte) 0
