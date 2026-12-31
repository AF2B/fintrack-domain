-- | Builds cells, sheets and files for the tests.
module FinTrack.Table.Build
  ( written
  , numeric
  , column
  , sheetsIn
  , textsOf
  , zipped
  )
where

import Codec.Archive.Zip (addEntryToArchive, emptyArchive, fromArchive, toEntry)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Text (Text)
import Data.Vector qualified as Vector
import FinTrack.Table (Cell (..), Row (..), Sheet (..))
import FinTrack.Table qualified as Table
import Test.Tasty.HUnit (assertFailure)

-- | A cell with a text that a person typed.
written :: Text -> Cell
written text = Cell{text, isNumber = False}

-- | A cell with a number.
numeric :: Text -> Cell
numeric text = Cell{text, isNumber = True}

-- | A sheet with only one column.
column :: [Text] -> Sheet
column values =
  Sheet
    { name = ""
    , rows =
        [Row{number, cells = Vector.singleton (written value)} | (number, value) <- zip [1 ..] values]
    , from1904 = False
    }

-- | Reads a file that must be good.
sheetsIn :: ByteString -> IO [Sheet]
sheetsIn = either (assertFailure . show) pure . Table.readSheets

-- | The texts of a sheet, line by line.
textsOf :: Sheet -> [[Text]]
textsOf sheet = [map (.text) (Vector.toList row.cells) | row <- sheet.rows]

-- | A zip file with some parts.
zipped :: [(FilePath, ByteString)] -> ByteString
zipped parts = LazyBytes.toStrict (fromArchive (foldr add emptyArchive parts))
 where
  add (name, content) = addEntryToArchive (toEntry name 0 (LazyBytes.fromStrict content))
