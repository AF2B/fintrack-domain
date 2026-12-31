-- | Reads lines whose cells are divided by a separator, such as the files @.csv@.
module FinTrack.Table.Separated
  ( readSheets
  )
where

import Control.Monad (foldM, guard)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Table.Sheet
import Prelude hiding (lines)

-- | Reads the only sheet of the text.
readSheets :: Text -> Either TableError [Sheet]
readSheets content = sheetsOf <$> foldM add (openSheet "" False noSheets) (linesOf separator (1 + skipped) text)
 where
  (separator, text, skipped) = findSeparator (withLineEnds content)
  add builder line = addRow line.number (map textCell line.cells) builder

-- | The old Mac ends a line with a return only.
withLineEnds :: Text -> Text
withLineEnds text
  | Text.any (== '\n') text = Text.replace "\r\n" "\n" text
  | otherwise = Text.map (\letter -> if letter == '\r' then '\n' else letter) text

data Line = Line
  { number :: Int
  -- ^ where it starts, since a cell with quotes may have many lines
  , cells :: [Text]
  }

linesOf :: Char -> Int -> Text -> [Line]
linesOf separator number text
  | Text.null text = []
  | otherwise =
      Line{number, cells} : linesOf separator (number + 1 + sum (map (Text.count "\n") cells)) rest
 where
  (cells, rest) = cellsOf separator text

-- | The cells of a line, and the text after its end.
cellsOf :: Char -> Text -> ([Text], Text)
cellsOf separator text = case Text.uncons rest of
  Just (next, following) | next == separator -> let (others, end) = cellsOf separator following in (cell : others, end)
  _ -> ([cell], Text.drop 1 rest)
 where
  (cell, rest) = fromMaybe (Text.break endsCell text) (quotedCell separator text)
  endsCell letter = letter == separator || letter == '\n'

-- | The most letters of a cell with quotes, above what Excel holds in one cell.
maximumQuotedLength :: Int
maximumQuotedLength = 64 * 1024

-- | The most quotes that are not doubled in one cell, far above what a person writes.
-- Both limits stop a broken file that would make every quote look ahead until the end.
maximumLooseQuotes :: Int
maximumLooseQuotes = 64

-- | Reads a cell that starts with a quote; nothing when it does not, or when the quote
-- never closes. Such a quote is a letter: it must not take the next lines with it.
--
-- A quote inside the cell that is not doubled is a mistake that many programs make. It
-- is accepted in one line only: past the end of the line, it is the sign that the first
-- quote is not closed.
quotedCell :: Char -> Text -> Maybe (Text, Text)
quotedCell separator text = do
  opened <- Text.stripPrefix "\"" (Text.dropWhile (== ' ') text)
  close [] 0 False (Text.take maximumQuotedLength opened) opened
 where
  -- The pieces come in reverse. "window" is what may still belong to the cell.
  close :: [Text] -> Int -> Bool -> Text -> Text -> Maybe (Text, Text)
  close pieces looseQuotes hadLineBreak window current = do
    let (piece, fromQuote) = Text.break (== '"') window
        hasLineBreak = hadLineBreak || Text.any (== '\n') piece
        rest = Text.drop (Text.length piece + 1) current
        windowRest = Text.drop 1 fromQuote
    guard (not (Text.null fromQuote) && looseQuotes < maximumLooseQuotes)
    guard (looseQuotes == 0 || not hasLineBreak)
    case Text.uncons rest of
      Just ('"', following) ->
        -- After a loose quote, the doubled ones are in doubt too.
        close
          ("\"" : piece : pieces)
          (looseQuotes + min looseQuotes 1)
          hasLineBreak
          (Text.drop 1 windowRest)
          following
      Just (next, _)
        | next /= separator && next /= '\n' ->
            close ("\"" : piece : pieces) (looseQuotes + 1) hasLineBreak windowRest rest
      _ -> Just (Text.concat (reverse (piece : pieces)), rest)

-- | The separators that people use, the most likely in Brazil first.
separators :: [Char]
separators = [';', ',', '\t', '|']

-- | The separator of a text, the text without the line that only names it, and how many
-- lines were taken out.
findSeparator :: Text -> (Char, Text, Int)
findSeparator text = case named of
  Just separator -> (separator, Text.drop 1 rest, 1)
  Nothing -> (mostRegular text, text, 0)
 where
  (first, rest) = Text.break (== '\n') text
  -- The first line that Excel understands and some programs write: "sep=;".
  named = do
    name <- Text.stripPrefix "sep=" (Text.toLower (Text.dropWhileEnd (== '\r') first))
    find ((== name) . Text.singleton) separators

-- | The separator that divides the most lines in the same way. A comma of cents is in
-- many lines too, but never as many times as the real separator.
mostRegular :: Text -> Char
mostRegular text =
  snd
    (foldl' better ((0, 0), ';') [(regularity separator sample, separator) | separator <- separators])
 where
  better best candidate = if comparing fst candidate best == GT then candidate else best
  sample = take sampledLines (Text.lines (Text.take sampledLetters text))
  sampledLines = 50 -- enough to pass the lines that a bank puts before the table
  sampledLetters = 256 * 1024

-- | How many lines have the most common number of separators, and that number.
regularity :: Char -> [Text] -> (Int, Int)
regularity separator lines = maximum ((0, 0) : [(times, count) | (count, times) <- Map.toList frequency])
 where
  frequency =
    Map.fromListWith
      (+)
      [(count, 1) | line <- lines, let count = countOutsideQuotes separator line, count > 0]

countOutsideQuotes :: Char -> Text -> Int
countOutsideQuotes separator line =
  sum
    [ Text.count (Text.singleton separator) part
    | (part, True) <- zip (Text.splitOn "\"" line) (cycle [True, False])
    ]
