-- | The container of an old file of Microsoft Office: a small file system with sectors
-- and a directory. The names are the ones of [MS-CFB], the public specification.
module FinTrack.Table.Compound
  ( signature
  , Stream (..)
  , streams
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.IntSet qualified as IntSet
import Data.List (unfoldr)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as Vector
import FinTrack.Table.Binary (word16At, word32At)

-- | How such a file starts.
signature :: ByteString
signature = Bytes.pack [0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1]

-- | One of the files inside the container.
data Stream = Stream
  { name :: Text
  , content :: ByteString
  }

-- | The streams of a container. A broken file gives fewer streams, or shorter ones.
streams :: ByteString -> [Stream]
streams file =
  [Stream{name = entry.name, content = contentOf entry} | entry <- entries, entry.kind == streamKind]
 where
  container = containerOf file
  entries = entriesOf (follow container.table container.sectorSize container.sectors (word32At 48 file))
  small =
    concatMap
      ( \entry ->
          [contentIn container.table container.sectorSize container.sectors entry | entry.kind == rootKind]
      )
      entries
  contentOf entry
    | entry.size >= word32At 56 file =
        contentIn container.table container.sectorSize container.sectors entry
    | otherwise = contentIn container.smallTable smallSectorSize (Bytes.concat (take 1 small)) entry
  streamKind = 2
  rootKind = 5

data Container = Container
  { sectorSize :: Int
  , sectors :: ByteString
  -- ^ everything after the header
  , table :: Vector Int
  -- ^ the sector that comes after each one
  , smallTable :: Vector Int
  -- ^ the same, for the small sectors where short streams live
  }

smallSectorSize :: Int
smallSectorSize = 64

containerOf :: ByteString -> Container
containerOf file =
  Container
    { sectorSize
    , sectors
    , table
    , smallTable = numbers (follow table sectorSize sectors (word32At 60 file))
    }
 where
  -- The size is 512 bytes, or 4096 in the last version of the format.
  sectorSize = if word16At 30 file == 12 then 4096 else 512
  sectors = Bytes.drop sectorSize file
  table = numbers (Bytes.concat (map (sectorAt sectorSize sectors) tableSectors))
  tableSectors = takeWhile isSector (inHeader <> inOthers)
  inHeader = [word32At (76 + 4 * index) file | index <- [0 .. 108]]
  inOthers =
    concatMap
      (init' . Vector.toList . numbers . sectorAt sectorSize sectors)
      (others IntSet.empty (word32At 68 file))
  -- The last number of a sector of this list tells the next one.
  init' list = zipWith const list (drop 1 list)
  others seen sector
    | not (isSector sector) || IntSet.member sector seen || Bytes.null found = []
    | otherwise = sector : others (IntSet.insert sector seen) (word32At (sectorSize - 4) found)
   where
    found = sectorAt sectorSize sectors sector

-- | The numbers above it are marks, such as the end of a chain.
isSector :: Int -> Bool
isSector sector = sector < 0xFFFFFFFA

sectorAt :: Int -> ByteString -> Int -> ByteString
sectorAt size sectors sector = Bytes.take size (Bytes.drop (sector * size) sectors)

numbers :: ByteString -> Vector Int
numbers content = Vector.generate (Bytes.length content `div` 4) (\index -> word32At (4 * index) content)

-- | Joins the sectors of a chain. One that comes back to itself ends there.
follow :: Vector Int -> Int -> ByteString -> Int -> ByteString
follow table size sectors = Bytes.concat . unfoldr next . (IntSet.empty,)
 where
  next (seen, sector)
    | not (isSector sector) || IntSet.member sector seen || Bytes.null found = Nothing
    | otherwise = Just (found, (IntSet.insert sector seen, fromMaybe maxBound (table Vector.!? sector)))
   where
    found = sectorAt size sectors sector

contentIn :: Vector Int -> Int -> ByteString -> Entry -> ByteString
contentIn table size sectors entry = Bytes.take entry.size (follow table size sectors entry.start)

data Entry = Entry
  { name :: Text
  , kind :: Int
  , start :: Int
  , size :: Int
  }

entriesOf :: ByteString -> [Entry]
entriesOf = map entryOf . unfoldr next
 where
  entrySize = 128
  next directory
    | Bytes.length directory < entrySize = Nothing
    | otherwise = Just (Bytes.splitAt entrySize directory)
  entryOf entry =
    Entry
      { name = Text.takeWhile (/= '\0') (decodeUtf16LEWith lenientDecode (Bytes.take 64 entry))
      , kind = maybe 0 fromIntegral (entry Bytes.!? 66)
      , start = word32At 116 entry
      , size = word32At 120 entry
      }
