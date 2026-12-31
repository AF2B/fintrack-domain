-- | Numbers inside a binary file, with the smallest byte first. After the end of the
-- content they are zero: a broken file gives strange values, and never a crash.
module FinTrack.Table.Binary
  ( byteAt
  , word16At
  , word32At
  , signed32At
  , doubleAt
  )
where

import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.Int (Int32)
import Data.Word (Word64)
import GHC.Float (castWord64ToDouble)

-- | One byte.
byteAt :: Int -> ByteString -> Int
byteAt offset content = maybe 0 fromIntegral (content Bytes.!? offset)

-- | A number of two bytes, never negative.
word16At :: Int -> ByteString -> Int
word16At = littleEndian 2

-- | A number of four bytes, never negative.
word32At :: Int -> ByteString -> Int
word32At = littleEndian 4

-- | A number of four bytes with a sign.
signed32At :: Int -> ByteString -> Int
signed32At offset content = fromIntegral (fromIntegral (word32At offset content) :: Int32)

-- | A floating point number of eight bytes.
doubleAt :: Int -> ByteString -> Double
doubleAt offset content = castWord64ToDouble (high `shiftL` 32 .|. low)
 where
  low = fromIntegral (word32At offset content) :: Word64
  high = fromIntegral (word32At (offset + 4) content)

littleEndian :: Int -> Int -> ByteString -> Int
littleEndian size offset content
  | offset + size > Bytes.length content = 0
  | otherwise =
      foldr (\index number -> number `shiftL` 8 .|. byteAt (offset + index) content) 0 [0 .. size - 1]
