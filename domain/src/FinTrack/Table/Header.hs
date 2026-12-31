-- | Finds what each column of a sheet is for by its name, wherever the program that
-- wrote the file put it.
module FinTrack.Table.Header
  ( Header
  , Names
  , find
  , rowsBelow
  , titles
  , position
  , hasColumn
  , cellOf
  , titleOf
  )
where

import Data.Foldable (toList)
import Data.List qualified as List
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Table.Name (fold)
import FinTrack.Table.Sheet (Cell (..), Row (..), Sheet (..), cellAt, emptyCell)

-- | The line that names the columns, and the ones that follow it.
data Header = Header
  { titles :: Row
  , rowsBelow :: [Row]
  , positions :: Map Text Int
  -- ^ where each name is, written as 'fold' does
  }

-- | The names that one column may have, as 'fold' writes them. When a sheet has two of
-- them, the first one here wins.
type Names = [Text]

-- | Looks for the first line that names what is wanted. Nothing means that the sheet is
-- about something else.
find :: (Header -> Bool) -> Sheet -> Maybe Header
find isWanted sheet = List.find isWanted (take maximumLinesBefore (mapMaybe header (List.tails sheet.rows)))
 where
  header = \case
    [] -> Nothing
    row : below -> Just Header{titles = row, rowsBelow = below, positions = positionsOf row}

-- | How many lines may come before the header: banks write the name, the account and the
-- period there.
maximumLinesBefore :: Int
maximumLinesBefore = 40

-- | When two columns have the same name, the first one is used. A column in dollars,
-- which some cards write next to the one in reais, has no name here.
positionsOf :: Row -> Map Text Int
positionsOf row = Map.fromListWith (\_ first -> first) (zipWith named (toList row.cells) [0 ..])
 where
  named cell place = (if "US$" `Text.isInfixOf` cell.text then "" else fold cell.text, place)

-- | The line with the names.
titles :: Header -> Row
titles = (.titles)

-- | The lines after the header.
rowsBelow :: Header -> [Row]
rowsBelow = (.rowsBelow)

-- | Where a column is, counted from 0.
position :: Header -> Names -> Maybe Int
position header = listToMaybe . mapMaybe (`Map.lookup` header.positions)

-- | Whether the sheet has a column.
hasColumn :: Header -> Names -> Bool
hasColumn header = isJust . position header

-- | The cell of a line in a column. It is empty when the sheet has no such column.
cellOf :: Header -> Names -> Row -> Cell
cellOf header names row = maybe emptyCell (`cellAt` row) (position header names)

-- | The name of a column as the file writes it.
titleOf :: Header -> Names -> Maybe Text
titleOf header names = (.text) . (`cellAt` header.titles) <$> position header names
