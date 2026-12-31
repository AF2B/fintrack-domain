-- | Reads the files that are a text: lines with separators, pages and statements.
module FinTrack.Table.Plain
  ( readSheets
  )
where

import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.Char (chr, ord)
import Data.Either (fromRight)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeLatin1, decodeUtf16BEWith, decodeUtf16LEWith, decodeUtf8')
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector.Unboxed (Vector)
import Data.Vector.Unboxed qualified as Vector
import FinTrack.Table.Page qualified as Page
import FinTrack.Table.Separated qualified as Separated
import FinTrack.Table.Sheet (Sheet, TableError (..))
import FinTrack.Table.Statement qualified as Statement

-- | Reads the only sheet of a text, after finding out what it is.
readSheets :: ByteString -> Either TableError [Sheet]
readSheets content
  | Text.any (== '\0') text = Left (Unreadable "binary content")
  | Statement.isStatement text = Statement.readSheets text
  | "<" `Text.isPrefixOf` Text.stripStart text = Page.readSheets text
  | otherwise = Separated.readSheets text
 where
  text = decode content

-- | The text of a file. One that does not say its encoding, and is not UTF-8, comes from
-- Windows.
decode :: ByteString -> Text
decode content
  | Just rest <- Bytes.stripPrefix "\xFF\xFE" content = decodeUtf16LEWith lenientDecode (whole rest)
  | Just rest <- Bytes.stripPrefix "\xFE\xFF" content = decodeUtf16BEWith lenientDecode (whole rest)
  | otherwise = fromRight (decodeWindows unmarked) (decodeUtf8' unmarked)
 where
  unmarked = fromMaybe content (Bytes.stripPrefix "\xEF\xBB\xBF" content)
  whole rest = Bytes.take (Bytes.length rest `div` 2 * 2) rest

-- | Windows-1252 is Latin-1, except for the letters from 0x80 to 0x9F.
decodeWindows :: ByteString -> Text
decodeWindows = Text.map letter . decodeLatin1
 where
  letter latin = maybe latin chr (windowsLetters Vector.!? (ord latin - 0x80))

windowsLetters :: Vector Int
windowsLetters =
  Vector.fromList $
    [ 0x20AC
    , 0xFFFD
    , 0x201A
    , 0x0192
    , 0x201E
    , 0x2026
    , 0x2020
    , 0x2021
    , 0x02C6
    , 0x2030
    , 0x0160
    , 0x2039
    , 0x0152
    , 0xFFFD
    , 0x017D
    , 0xFFFD
    ]
      <> [ 0xFFFD
         , 0x2018
         , 0x2019
         , 0x201C
         , 0x201D
         , 0x2022
         , 0x2013
         , 0x2014
         , 0x02DC
         , 0x2122
         , 0x0161
         , 0x203A
         , 0x0153
         , 0xFFFD
         , 0x017E
         , 0x0178
         ]
