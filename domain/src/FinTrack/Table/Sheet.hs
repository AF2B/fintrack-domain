-- | The cells of a file, whatever its format, and the limits a file must respect.
module FinTrack.Table.Sheet
  ( Sheet (..)
  , Row (..)
  , Cell (..)
  , cellAt
  , emptyCell
  , textCell
  , numberCell
  , TableError (..)
  , maximumRows
  , maximumColumns

    -- * Building
  , Builder
  , noSheets
  , openSheet
  , addRow
  , hasSheet
  , sheetsOf
  )
where

import Data.List (dropWhileEnd)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector (Vector)
import Data.Vector qualified as Vector

-- | One visible sheet of a file.
data Sheet = Sheet
  { name :: Text
  -- ^ empty in a text, which has only one sheet
  , rows :: [Row]
  , from1904 :: Bool
  -- ^ the days are counted from 1904, as old versions of Excel for Mac did
  }
  deriving stock (Eq, Show)

-- | A line that has some content.
data Row = Row
  { number :: Int
  -- ^ as the program that opens the file shows it, from 1
  , cells :: Vector Cell
  }
  deriving stock (Eq, Show)

-- | The content of a cell, without the spaces around it.
data Cell = Cell
  { text :: Text
  , isNumber :: Bool
  -- ^ the file holds a number, written here with @.@ and no thousands. In any other
  -- cell, the separators depend on who typed them.
  }
  deriving stock (Eq, Show)

-- | The cell of a column, counted from 0. One that the line does not have is empty.
cellAt :: Int -> Row -> Cell
cellAt column row = fromMaybe emptyCell (row.cells Vector.!? column)

-- | A cell without content.
emptyCell :: Cell
emptyCell = Cell{text = "", isNumber = False}

-- | A cell that holds a text.
textCell :: Text -> Cell
textCell content = Cell{text = Text.strip content, isNumber = False}

-- | A cell that holds a number, written with @.@.
numberCell :: Text -> Cell
numberCell content = Cell{text = content, isNumber = True}

-- | Why a file cannot be read.
data TableError
  = -- | It is not a spreadsheet, for the reason given.
    Unreadable Text
  | -- | It is protected by a password.
    Protected
  | -- | It is longer than the limits allow.
    TooLong
  deriving stock (Eq, Show)

-- | The most lines of a sheet. It leaves room for decades of entries.
maximumRows :: Int
maximumRows = 100_000

-- | The most columns read from a line.
maximumColumns :: Int
maximumColumns = 256

-- | The most cells of a file. It stops a small file that expands without end.
maximumCells :: Int
maximumCells = 2_000_000

-- | Gathers the lines of a file and enforces its limits.
data Builder = Builder
  { sheets :: [Sheet]
  -- ^ the last one first, and its lines too
  , rowCount :: Int
  , cellCount :: Int
  }

-- | A file without any sheet yet.
noSheets :: Builder
noSheets = Builder{sheets = [], rowCount = 0, cellCount = 0}

-- | Starts a sheet, which receives the next lines.
openSheet
  :: Text
  -- ^ its name
  -> Bool
  -- ^ whether its days are counted from 1904
  -> Builder
  -> Builder
openSheet name from1904 builder =
  builder{sheets = Sheet{name, rows = [], from1904} : builder.sheets, rowCount = 0}

-- | Keeps a line of the last sheet, unless it is blank.
addRow
  :: Int
  -- ^ the number of the line, from 1
  -> [Cell]
  -> Builder
  -> Either TableError Builder
addRow number cells builder = case (kept, builder.sheets) of
  ([], _) -> Right builder
  (_, []) -> Right builder
  (_, sheet : others)
    | builder.rowCount == maximumRows || cellCount > maximumCells -> Left TooLong
    | otherwise ->
        Right
          Builder
            { sheets = sheet{rows = Row{number, cells = Vector.fromList kept} : sheet.rows} : others
            , rowCount = builder.rowCount + 1
            , cellCount
            }
 where
  kept = dropWhileEnd (Text.null . (.text)) (take maximumColumns cells)
  cellCount = builder.cellCount + length kept

-- | Tells whether some sheet was started.
hasSheet :: Builder -> Bool
hasSheet builder = not (null builder.sheets)

-- | The sheets, in the order of the file.
sheetsOf :: Builder -> [Sheet]
sheetsOf builder = [sheet{rows = reverse sheet.rows} | sheet <- reverse builder.sheets]
