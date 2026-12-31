-- | Reads the dates that people and programs write in a spreadsheet.
module FinTrack.Table.Date
  ( Convention
  , conventionOf
  , brazilian
  , parse
  , parseMonth
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isAlpha, isDigit, isNumber)
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import Data.Time.Calendar (addDays, fromGregorian)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Decimal qualified as Decimal
import FinTrack.Table.Sheet (Cell (..), Sheet (..), cellAt)

-- | How the dates of a column are written.
data Convention = Convention
  { from1904 :: Bool
  , order :: Order
  }

-- | What comes first in @04/05/2026@.
data Order = DayFirst | MonthFirst
  deriving stock (Eq)

-- | Reads @04/05/2026@ as a Brazilian does: the fourth of May.
brazilian :: Convention
brazilian = Convention{from1904 = False, order = DayFirst}

-- | Learns from a column how its dates are written. The month only comes first when
-- some date cannot be read otherwise, such as @04/15/2026@, and none denies it.
conventionOf
  :: Int
  -- ^ the column, counted from 0
  -> Sheet
  -> Convention
conventionOf column sheet = Convention{from1904 = sheet.from1904, order}
 where
  order =
    if any (isLateMonth . snd) pairs && not (any (isLateMonth . fst) pairs)
      then MonthFirst
      else DayFirst
  pairs = mapMaybe (firstNumbers . cellAt column) sheet.rows
  isLateMonth month = month > (12 :: Int)

-- | The two first numbers of a date such as @04/05/2026@.
firstNumbers :: Cell -> Maybe (Int, Int)
firstNumbers cell = case partsOf cell.text of
  [first, second, _] | not cell.isNumber, Text.length first /= yearDigits -> (,) <$> number first <*> number second
  _ -> Nothing

yearDigits :: Int
yearDigits = 4

-- | Reads the day of a cell: a date of Excel, @2026-04-15@, @15/04/2026@, @15/04/26@,
-- @15 de abril de 2026@ and the like, with or without the time.
parse :: Convention -> Cell -> Maybe Date
parse convention cell = parseCompact cell.text <|> parseOther
 where
  parseOther
    | cell.isNumber = parseSerial convention cell.text
    | otherwise = parseParts convention (partsOf cell.text)

parseParts :: Convention -> [Text] -> Maybe Date
parseParts convention = \case
  [first, second, third]
    | Text.length first == yearDigits -> assemble first second third
    | convention.order == MonthFirst || Text.any isAlpha (Text.take 1 first) ->
        assemble third first second
    | otherwise -> assemble third second first
  _ -> Nothing

-- | Reads the month of a cell: @2026-04@, @04/2026@, @abril de 2026@, or the month of a
-- date.
parseMonth :: Convention -> Cell -> Maybe Month
parseMonth convention cell = Calendar.monthOf <$> day
 where
  day = case partsOf cell.text of
    [first, second]
      | not cell.isNumber ->
          if Text.length first == yearDigits then assemble first second "1" else assemble second first "1"
    _ -> parse convention cell

-- | Reads a date without separators, as some banks write it: @20260415@.
parseCompact :: Text -> Maybe Date
parseCompact text = do
  guard (Text.length text == 8)
  let (year, rest) = Text.splitAt yearDigits text
      (month, day) = Text.splitAt 2 rest
  Calendar.parseDate (Text.intercalate "-" [year, month, day])

-- | Reads the number of days that Excel keeps for a date.
parseSerial :: Convention -> Text -> Maybe Date
parseSerial convention text = do
  serial <- Decimal.parse text
  guard (serial >= 0 && serial <= lastSerial)
  Calendar.dateOf (addDays (floor serial + correction serial) start)
 where
  -- The last day that Excel knows: 31/12/9999.
  lastSerial = 2_958_465
  start = if convention.from1904 then fromGregorian 1904 1 1 else fromGregorian 1899 12 30
  -- Excel believes that 1900 had a February 29, so the days before it are one ahead.
  correction serial = if not convention.from1904 && serial < 60 then 1 else 0

-- | The parts of a date, without the time, the day of the week and the words that join
-- them.
partsOf :: Text -> [Text]
partsOf text = maybe [] (filter isPart . Text.split isDivision) (withoutClock text)
 where
  -- The ordinal of "1º de abril" counts as a letter.
  isDivision letter = letter == 'º' || not (isAlpha letter || isNumber letter)
  isPart part = not (Text.null part || isHour part || Text.toLower part `Set.member` silentWords)

-- | Takes out a time such as @10:30@, which must come after the date.
withoutClock :: Text -> Maybe Text
withoutClock text
  | Text.null clock = Just text
  | Text.null before = Nothing
  | otherwise = Just (Text.dropEnd 1 before)
 where
  (untilClock, clock) = Text.break (== ':') text
  before = Text.dropWhileEnd (`notElem` [' ', 'T', ',']) untilClock

-- | Tells a time such as @10h30@ or @10h@, which has no colon.
isHour :: Text -> Bool
isHour part = not (Text.null rest) && not (Text.null hours) && areDigits hours && areDigits (Text.drop 1 rest)
 where
  (hours, rest) = Text.break (== 'h') (Text.toLower part)

-- | Words around a date that say nothing that the date does not.
silentWords :: Set Text
silentWords =
  Set.fromList $
    ["de", "às", "as"]
      <> ["feira", "domingo", "segunda", "terça", "quarta", "quinta", "sexta", "sábado", "sabado"]
      <> ["dom", "seg", "ter", "qua", "qui", "sex", "sáb", "sab"]
      <> ["sunday", "monday", "tuesday", "wednesday", "thursday", "friday", "saturday"]
      <> ["sun", "mon", "tue", "wed", "thu", "fri", "sat"]

assemble
  :: Text
  -- ^ the year, with four digits or two
  -> Text
  -- ^ the month, by number or by name
  -> Text
  -- ^ the day
  -> Maybe Date
assemble yearText monthText dayText = do
  year <- fullYear (Text.length yearText) =<< number yearText
  month <- number monthText <|> monthByName monthText
  day <- number dayText
  Calendar.makeDate (toInteger year) month day

-- | Completes a year of two digits: it is of this century up to 69.
fullYear :: Int -> Int -> Maybe Int
fullYear size year
  | size == yearDigits = Just year
  | size /= 2 = Nothing
  | year < 70 = Just (2000 + year)
  | otherwise = Just (1900 + year)

-- | Finds a month by the start of its name, in Portuguese or in English.
monthByName :: Text -> Maybe Int
monthByName name = lookup (Text.take 3 (Text.toLower name)) names
 where
  names =
    zip ["jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez"] [1 ..]
      <> [("feb", 2), ("apr", 4), ("may", 5), ("aug", 8), ("sep", 9), ("oct", 10), ("dec", 12)]

number :: Text -> Maybe Int
number text = do
  guard (not (Text.null text) && Text.length text <= yearDigits && areDigits text)
  either (const Nothing) (Just . fst) (Read.decimal text)

areDigits :: Text -> Bool
areDigits = Text.all (\letter -> isDigit letter && letter <= '9')
