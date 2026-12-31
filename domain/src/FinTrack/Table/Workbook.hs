-- | Reads the @.xlsx@ and @.xlsm@ files of Excel since 2007.
module FinTrack.Table.Workbook
  ( readSheets
  )
where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.Char (isAsciiUpper, isDigit, ord)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import Data.Vector (Vector)
import Data.Vector qualified as Vector
import FinTrack.Decimal qualified as Decimal
import FinTrack.Table.Amount (looksGrouped)
import FinTrack.Table.Archive (Archive)
import FinTrack.Table.Archive qualified as Archive
import FinTrack.Table.Sheet
import FinTrack.Table.Xml (Attributes, Event (..), attribute, walk)

-- | Reads the visible sheets of the file.
readSheets :: Archive -> Either TableError [Sheet]
readSheets archive = do
  workbook <- Archive.readPart "xl/workbook.xml" archive >>= walk stepWorkbook noWorkbook
  relations <- Archive.readPart "xl/_rels/workbook.xml.rels" archive >>= walk stepRelations []
  strings <- readStrings relations archive
  sheetsOf
    <$> foldM (readSheet archive relations strings workbook.isFrom1904) noSheets (reverse workbook.sheets)

data Workbook = Workbook
  { sheets :: [Listed]
  -- ^ the last one first
  , isFrom1904 :: Bool
  }

-- | A visible sheet, with the relation that names its part.
data Listed = Listed
  { name :: Text
  , relation :: Text
  }

noWorkbook :: Workbook
noWorkbook = Workbook{sheets = [], isFrom1904 = False}

stepWorkbook :: Workbook -> Event -> Either TableError Workbook
stepWorkbook workbook = \case
  Start "workbookPr" attributes -> Right workbook{isFrom1904 = attribute "date1904" attributes `elem` ["1", "true"]}
  Start "sheet" attributes
    | attribute "state" attributes `elem` ["", "visible"] ->
        Right
          workbook
            { sheets =
                Listed{name = attribute "name" attributes, relation = attribute "id" attributes} : workbook.sheets
            }
  _ -> Right workbook

-- | Links a workbook to its other parts.
data Relation = Relation
  { key :: Text
  , kind :: Text
  , target :: FilePath
  }

stepRelations :: [Relation] -> Event -> Either TableError [Relation]
stepRelations relations = \case
  Start "Relationship" attributes ->
    Right $
      Relation
        { key = attribute "Id" attributes
        , kind = Text.takeWhileEnd (/= '/') (attribute "Type" attributes)
        , target = partName (attribute "Target" attributes)
        }
        : relations
  _ -> Right relations

-- | The name of a part: a target is absolute, or relative to the folder of the workbook.
partName :: Text -> FilePath
partName target = Text.unpack (fromMaybe ("xl/" <> target) (Text.stripPrefix "/" target))

-- | The texts that the cells share; a file without any text does not have them.
readStrings :: [Relation] -> Archive -> Either TableError (Vector Text)
readStrings relations archive = case find ((== "sharedStrings") . (.kind)) relations of
  Just relation
    | Archive.hasPart relation.target archive -> do
        strings <- Archive.readPart relation.target archive >>= walk stepStrings noStrings
        pure (Vector.fromList (reverse strings.texts))
  _ -> Right Vector.empty

data Strings = Strings
  { texts :: [Text]
  -- ^ the last one first
  , rich :: Rich
  }

noStrings :: Strings
noStrings = Strings{texts = [], rich = noRich}

stepStrings :: Strings -> Event -> Either TableError Strings
stepStrings strings = \case
  Start "si" _ -> Right strings{rich = noRich}
  End "si" -> Right strings{texts = richText strings.rich : strings.texts}
  event -> Right strings{rich = stepRich event strings.rich}

-- | A text made of pieces, each with its own font.
data Rich = Rich
  { pieces :: [Text]
  , isInText :: Bool
  , isInReading :: Bool
  -- ^ in the pronunciation of a word, which Asian languages write over it
  }

noRich :: Rich
noRich = Rich{pieces = [], isInText = False, isInReading = False}

richText :: Rich -> Text
richText rich = Text.concat (reverse rich.pieces)

stepRich :: Event -> Rich -> Rich
stepRich event rich = case event of
  Start "rPh" _ -> rich{isInReading = True}
  End "rPh" -> rich{isInReading = False}
  Start "t" _ -> rich{isInText = not rich.isInReading}
  End "t" -> rich{isInText = False}
  Characters text | rich.isInText -> rich{pieces = text : rich.pieces}
  _ -> rich

readSheet
  :: Archive
  -> [Relation]
  -> Vector Text
  -- ^ the texts that the cells share
  -> Bool
  -- ^ whether the days are counted from 1904
  -> Builder
  -> Listed
  -> Either TableError Builder
readSheet archive relations strings from1904 builder sheet =
  case find ((== sheet.relation) . (.key)) relations of
    Nothing -> Left (Unreadable ("no part for the sheet " <> sheet.name))
    Just relation
      | relation.kind /= "worksheet" -> Right builder -- a chart, or macros
      | otherwise -> do
          content <- Archive.readPart relation.target archive
          (.builder) <$> walk (stepSheet strings) (startSheet (openSheet sheet.name from1904 builder)) content

data Reader = Reader
  { builder :: Builder
  , line :: Int
  , cells :: [Cell]
  -- ^ of the open line, the last one first
  , width :: Int
  -- ^ how many cells the open line has
  , open :: OpenCell
  }

data OpenCell = OpenCell
  { column :: Int
  , cellType :: Text
  , value :: [Text]
  , isInValue :: Bool
  , inline :: Rich
  }

startSheet :: Builder -> Reader
startSheet builder = Reader{builder, line = 0, cells = [], width = 0, open = cellAtColumn 0 ""}

cellAtColumn :: Int -> Text -> OpenCell
cellAtColumn column cellType = OpenCell{column, cellType, value = [], isInValue = False, inline = noRich}

stepSheet :: Vector Text -> Reader -> Event -> Either TableError Reader
stepSheet strings reader = \case
  Start "row" attributes -> Right reader{line = lineOf attributes (reader.line + 1), cells = [], width = 0}
  End "row" -> do
    builder <- addRow reader.line (reverse reader.cells) reader.builder
    Right reader{builder, cells = [], width = 0}
  Start "c" attributes -> Right reader{open = cellAtColumn (columnOf attributes reader.width) (attribute "t" attributes)}
  End "c" -> Right (closeCell strings reader)
  event -> Right reader{open = stepCell event reader.open}

stepCell :: Event -> OpenCell -> OpenCell
stepCell event open = case event of
  Start "v" _ -> open{isInValue = True}
  End "v" -> open{isInValue = False}
  Characters text | open.isInValue -> open{value = text : open.value}
  _ -> open{inline = stepRich event open.inline}

closeCell :: Vector Text -> Reader -> Reader
closeCell strings reader
  | column < reader.width || column >= maximumColumns = reader
  | otherwise =
      reader
        { cells = cell : replicate (column - reader.width) emptyCell <> reader.cells
        , width = column + 1
        }
 where
  column = reader.open.column
  cell = cellOf strings reader.open

cellOf :: Vector Text -> OpenCell -> Cell
cellOf strings open = case open.cellType of
  "s" -> typed (fromMaybe "" (index raw >>= (strings Vector.!?)))
  "inlineStr" -> typed (richText open.inline)
  "str" -> typed raw
  _ -> (textCell raw){isNumber = isJust (Decimal.parse (Text.strip raw))}
 where
  raw = Text.concat (reverse open.value)
  index text = either (const Nothing) (Just . fst) (Read.decimal text)

-- | A number that somebody typed as a text is still a number. Only @1.234@ changes its
-- meaning: a thousand when it is a text, a little more than one when it is a number.
typed :: Text -> Cell
typed text = cell{isNumber = isJust (Decimal.parse cell.text) && not (looksGrouped cell.text)}
 where
  cell = textCell text

lineOf :: Attributes -> Int -> Int
lineOf attributes next = case Read.decimal (attribute "r" attributes) of
  Right (line, "") | line >= next && line <= lastLine -> line
  _ -> next
 where
  lastLine = 1_048_576 -- of Excel

-- | The column of a cell such as @AB12@, counted from 0.
columnOf :: Attributes -> Int -> Int
columnOf attributes next
  | Text.null letters || Text.length letters > 3 || not (Text.all isDigit rest) = next
  | otherwise = Text.foldl' (\total letter -> total * 26 + ord letter - ord 'A' + 1) 0 letters - 1
 where
  (letters, rest) = Text.span isAsciiUpper (attribute reference attributes)
  reference = "r" :: ByteString
