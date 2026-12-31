-- | Reads the tables of a page. Some banks export one with the name @.xls@, which Excel
-- opens.
module FinTrack.Table.Page
  ( readSheets
  )
where

import Control.Monad (foldM)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import FinTrack.Table.Sheet
import Text.HTML.TagSoup (Tag (..), parseTags)

-- | Reads every table as lines of one sheet.
readSheets :: Text -> Either TableError [Sheet]
readSheets text = do
  page <- foldM step start (parseTags text) >>= endRow
  if page.line == 0 then Left (Unreadable "a page without a table") else Right (sheetsOf page.builder)
 where
  start =
    Page
      { builder = openSheet "" False noSheets
      , line = 0
      , cells = []
      , width = 0
      , hasLine = False
      , open = Nothing
      , taken = IntMap.empty
      }

-- | Gathers the cells of a page. The end tags are optional in HTML, so the start of a
-- cell also ends the previous one.
data Page = Page
  { builder :: Builder
  , line :: Int
  , cells :: [Cell]
  -- ^ of the open line, the last one first
  , width :: Int
  -- ^ how many cells the open line has
  , hasLine :: Bool
  -- ^ whether a line is open; some pages forget to open it
  , open :: Maybe OpenCell
  , taken :: IntMap Int
  -- ^ in how many lines a merged cell still is, by column; it includes the line where
  -- the cell starts
  }

data OpenCell = OpenCell
  { pieces :: [Text]
  , columns :: Int
  , lines :: Int
  }

step :: Page -> Tag Text -> Either TableError Page
step page = \case
  TagOpen name attributes -> case Text.toLower name of
    "table" -> do
      ended <- endRow page
      Right ended{taken = IntMap.empty}
    "tr" -> startRow <$> endRow page
    tag | isCell tag -> Right (startCell attributes (endCell page))
    "br" -> Right (write " " page)
    _ -> Right page
  TagClose name | isCell (Text.toLower name) -> Right (endCell page)
  TagText text -> Right (write text page)
  _ -> Right page
 where
  isCell tag = tag == "td" || tag == "th"

write :: Text -> Page -> Page
write text page = page{open = (\cell -> cell{pieces = text : cell.pieces}) <$> page.open}

startRow :: Page -> Page
startRow page =
  page{line = page.line + 1, hasLine = True, taken = IntMap.filter (> 0) (subtract 1 <$> page.taken)}

startCell :: [(Text, Text)] -> Page -> Page
startCell attributes page =
  inLine
    { open =
        Just
          OpenCell{pieces = [], columns = spanOf "colspan" attributes, lines = spanOf "rowspan" attributes}
    }
 where
  inLine = if page.hasLine then page else startRow page

endRow :: Page -> Either TableError Page
endRow page = do
  builder <- addRow ended.line (reverse ended.cells) ended.builder
  Right ended{builder, cells = [], width = 0, hasLine = False}
 where
  ended = endCell page

-- | Places the open cell after the ones that come from the lines above, and leaves blank
-- the others that it takes.
endCell :: Page -> Page
endCell page = case page.open of
  Nothing -> page
  Just open ->
    let position = firstFree page.taken page.width
        columns = min open.columns (maximumColumns - position)
        cell = textCell (Text.unwords (Text.words (Text.concat (reverse open.pieces))))
     in if columns < 1
          then page{open = Nothing}
          else
            page
              { open = Nothing
              , cells =
                  replicate (columns - 1) emptyCell
                    <> (cell : replicate (position - page.width) emptyCell)
                    <> page.cells
              , width = position + columns
              , taken = foldr (`IntMap.insert` open.lines) page.taken [position .. position + columns - 1]
              }

firstFree :: IntMap Int -> Int -> Int
firstFree taken column
  | column < maximumColumns && IntMap.member column taken = firstFree taken (column + 1)
  | otherwise = column

-- | How many columns or lines a cell takes: one, unless it is merged.
spanOf :: Text -> [(Text, Text)] -> Int
spanOf name attributes = case Read.decimal . Text.take 9 . Text.strip <$> lookup name attributes of
  Just (Right (count, "")) -> max count 1
  _ -> 1
