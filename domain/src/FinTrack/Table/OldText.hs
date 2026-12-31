-- | The texts of an old Excel file. A long list of them goes on through many records.
module FinTrack.Table.OldText
  ( many
  , one
  , short
  )
where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.List (unfoldr)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf16LEWith)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import FinTrack.Table.Binary (byteAt, word16At, word32At)

-- | What is left to read. After the end, everything is zero.
type Segments = [ByteString]

-- | Every shared text of a workbook: a cell only keeps the number of its text.
many
  :: [ByteString]
  -- ^ body of the record and of the ones that continue it
  -> Vector Text
many segments = Vector.fromList (take count (unfoldr next texts))
 where
  -- How many cells have a text comes first, and says nothing useful.
  (header, texts) = takeBytes 8 segments
  count = word32At 4 header
  next current
    | isDone current = Nothing
    | otherwise = Just (textIn current)

-- | The text of a record that has only one.
one :: ByteString -> Text
one body = fst (textIn [body])

-- | The name of a sheet, whose length takes one byte.
short :: ByteString -> Text
short body = fst (letters (byteAt 0 body) (testBit (byteAt 1 body) wideFlag) [Bytes.drop 2 body])

-- Flags of a text: two bytes for each letter, data of Asian languages after the
-- letters, and changes of font after them.
wideFlag, extraFlag, formatFlag :: Int
wideFlag = 0
extraFlag = 2
formatFlag = 3

textIn :: Segments -> (Text, Segments)
textIn segments = (text, snd (takeBytes (runs * formatRunSize + extra) afterText))
 where
  (header, afterHeader) = takeBytes 3 segments
  flags = byteAt 2 header
  (runs, afterRuns) = numberWhen formatFlag 2 word16At afterHeader
  (extra, afterExtra) = numberWhen extraFlag 4 word32At afterRuns
  (text, afterText) = letters (word16At 0 header) (testBit flags wideFlag) afterExtra
  formatRunSize = 4
  numberWhen flag size read' current
    | testBit flags flag = let (bytes, rest) = takeBytes size current in (read' 0 bytes, rest)
    | otherwise = (0, current)

-- | Reads the letters of a text. When they go on in the next record, it starts by telling
-- again how wide they are.
letters :: Int -> Bool -> Segments -> (Text, Segments)
letters count isWide = \case
  segment : rest
    | count > 0 ->
        let width = if isWide then 2 else 1
            taken = min count (Bytes.length segment `div` width)
            (content, left) = Bytes.splitAt (taken * width) segment
            found = if isWide then decodeUtf16LEWith lenientDecode content else decodeLatin1 content
         in if taken == count
              then (found, left : rest)
              else
                let (flags, following) = takeBytes 1 rest
                    (others, end) = letters (count - taken) (testBit (byteAt 0 flags) wideFlag) following
                 in (found <> others, end)
  segments -> (Text.empty, segments)

isDone :: Segments -> Bool
isDone = all Bytes.null

-- | Takes some bytes, even across segments. There are fewer of them at the end.
takeBytes :: Int -> Segments -> (ByteString, Segments)
takeBytes count = \case
  segment : rest
    | count <= Bytes.length segment ->
        let (taken, left) = Bytes.splitAt count segment in (taken, left : rest)
    | otherwise ->
        let (others, left) = takeBytes (count - Bytes.length segment) rest in (segment <> others, left)
  [] -> (Bytes.empty, [])
