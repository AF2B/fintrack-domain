-- | Reads the @.ods@ files of LibreOffice.
module FinTrack.Table.Document
  ( isDocument
  , readSheets
  )
where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import FinTrack.Decimal qualified as Decimal
import FinTrack.Table.Archive (Archive)
import FinTrack.Table.Archive qualified as Archive
import FinTrack.Table.Sheet
import FinTrack.Table.Xml (Attributes, Event (..), attribute, walk)

documentPart, manifestPart :: FilePath
documentPart = "content.xml"
manifestPart = "META-INF/manifest.xml"

-- | Tells an @.ods@ file from the other zip files, such as an @.xlsx@.
isDocument :: Archive -> Bool
isDocument = Archive.hasPart documentPart

-- | Reads the visible sheets of the file.
readSheets :: Archive -> Either TableError [Sheet]
readSheets archive
  | isEncrypted = Left Protected
  | otherwise = do
      content <- Archive.readPart documentPart archive
      reader <- walk step start content
      case reader.place of
        Outside -> Right (sheetsOf reader.builder)
        _ -> Left (Unreadable "the content ends too soon")
 where
  isEncrypted =
    either (const False) ("encryption-data" `Bytes.isInfixOf`) (Archive.readPart manifestPart archive)
  start = Reader{builder = noSheets, style = "", hidden = Set.empty, line = 0, place = Outside}

data Reader = Reader
  { builder :: Builder
  , style :: Text
  -- ^ the last one that started
  , hidden :: Set Text
  -- ^ styles of the hidden sheets
  , line :: Int
  , place :: Place
  }

-- | Where in the content the reading is.
data Place
  = Outside
  | -- | In a line that repeats some times, with its cells in reverse.
    InRow Int [Cell]
  | -- | In a cell of that line, with its text in reverse.
    InCell Int [Cell] OpenCell
  | -- | In an element that is not read, with how many are open and where to go back to.
    Skipping Int Place

data OpenCell = OpenCell
  { depth :: Int
  , attributes :: Attributes
  , pieces :: [Text]
  }

step :: Reader -> Event -> Either TableError Reader
step reader event = case (reader.place, event) of
  (Outside, Start name attributes) -> Right (startOutside name attributes reader)
  (Outside, _) -> Right reader
  (Skipping depth back, Start _ _) -> move (Skipping (depth + 1) back)
  (Skipping depth back, End _) -> move (if depth == 1 then back else Skipping (depth - 1) back)
  (Skipping _ _, Characters _) -> Right reader
  (InRow times cells, Start _ attributes) -> move (InCell times cells OpenCell{depth = 1, attributes, pieces = []})
  (InRow times cells, End _) -> addRepeated times (reverse cells) reader{place = Outside}
  (InRow _ _, Characters _) -> Right reader
  (InCell times cells open, _) -> move (stepInCell times cells open event)
 where
  move place = Right reader{place}

startOutside :: ByteString -> Attributes -> Reader -> Reader
startOutside name attributes reader = case name of
  "style" -> reader{style = attribute "name" attributes}
  "table-properties"
    | attribute "display" attributes == "false" ->
        reader{hidden = Set.insert reader.style reader.hidden}
  "table"
    | attribute "style-name" attributes `Set.member` reader.hidden -> skip
    | otherwise ->
        reader{builder = openSheet (attribute "name" attributes) False reader.builder, line = 0}
  "table-row"
    | hasSheet reader.builder ->
        reader{place = InRow (repetitions "number-rows-repeated" attributes) []}
    | otherwise -> skip
  _ -> reader
 where
  skip = reader{place = Skipping 1 Outside}

stepInCell :: Int -> [Cell] -> OpenCell -> Event -> Place
stepInCell times cells open = \case
  Characters text -> InCell times cells open{pieces = text : open.pieces}
  -- The comments that a person leaves on a cell are not its content.
  Start "annotation" _ -> Skipping 1 (InCell times cells open)
  Start name _ -> InCell times cells open{depth = open.depth + 1, pieces = spaceBefore name : open.pieces}
  End _
    | open.depth > 1 -> InCell times cells open{depth = open.depth - 1}
    | otherwise -> InRow times (replicate repeated (closeCell open) <> cells)
 where
  repeated = min (repetitions "number-columns-repeated" open.attributes) (maximumColumns - length cells)

-- | Separates a new paragraph, a tab or a space from what comes before. Only a change
-- of style or a link goes on with the same word.
spaceBefore :: ByteString -> Text
spaceBefore name = if name == "span" || name == "a" then "" else " "

-- | Prefers the value to the text, which is how the person sees it.
closeCell :: OpenCell -> Cell
closeCell open = case attribute "value-type" open.attributes of
  kind | kind `elem` ["float", "currency", "percentage"], isJust (Decimal.parse value) -> numberCell value
  "date" | not (Text.null day) -> textCell (Text.take (Text.length "2026-04-10") day)
  _ -> textCell (Text.unwords (Text.words (Text.concat (reverse open.pieces))))
 where
  value = attribute "value" open.attributes
  day = attribute "date-value" open.attributes

-- | Adds a line as many times as the file repeats it. The blank lines up to the end of
-- the sheet come as one that repeats a million times.
addRepeated :: Int -> [Cell] -> Reader -> Either TableError Reader
addRepeated times cells reader
  | all (Text.null . (.text)) cells = Right after
  | otherwise = do
      builder <-
        foldM
          (\current line -> addRow line cells current)
          reader.builder
          [reader.line + 1 .. reader.line + times]
      Right after{builder}
 where
  after = reader{line = reader.line + times}

-- | How many times a line or a cell repeats: once, unless the file says otherwise.
repetitions :: ByteString -> Attributes -> Int
repetitions name attributes = case Read.decimal (Text.take 9 (attribute name attributes)) of
  Right (times, "") | times >= 1 -> times
  _ -> 1
