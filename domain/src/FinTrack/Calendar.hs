-- | Days and months without a time zone, as a financial record needs them.
module FinTrack.Calendar
  ( -- * Months
    Month
  , parseMonth
  , renderMonth
  , makeMonth
  , yearOf
  , monthOfYear
  , addMonths
  , monthsUntil
  , monthsFrom

    -- * Days
  , Date
  , parseDate
  , renderDate
  , dateOf
  , makeDate
  , toDay
  , monthOf
  , dayOfMonth
  , dayIn
  , addMonthsToDate
  , daysUntil
  )
where

import Control.Monad (guard)
import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey (..)
  , FromJSONKeyFunction (..)
  , ToJSON (..)
  , ToJSONKey (..)
  , withText
  )
import Data.Aeson.Types (toJSONKeyText)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import Data.Time.Calendar (Day)
import Data.Time.Calendar qualified as Time
import Data.Time.Calendar.Month qualified as Time
import Web.HttpApiData (FromHttpApiData (..))

-- | The first and the last year accepted from outside. They leave room for any plan
-- in months.
firstYear, lastYear :: Integer
firstYear = 1900
lastYear = 2200

-- | A month of a year.
newtype Month = Month Time.Month
  deriving stock (Show)
  deriving newtype (Eq, Ord, Enum)

-- | A day that exists in the calendar.
newtype Date = Date Day
  deriving stock (Show)
  deriving newtype (Eq, Ord)

-- | Reads a month such as @2026-04@.
parseMonth :: Text -> Maybe Month
parseMonth text = case Text.splitOn "-" text of
  [year, month] -> do
    yearNumber <- digits 4 year
    monthNumber <- digits 2 month
    makeMonth yearNumber (fromInteger monthNumber)
  _ -> Nothing

-- | Writes a month as 'parseMonth' reads it.
renderMonth :: Month -> Text
renderMonth month = padded 4 (yearOf month) <> "-" <> padded 2 (toInteger (monthOfYear month))

-- | Builds a month of an accepted year.
makeMonth
  :: Integer
  -- ^ the year
  -> Int
  -- ^ the month, from 1 to 12
  -> Maybe Month
makeMonth year month = do
  guard (firstYear <= year && year <= lastYear)
  Month <$> Time.fromYearMonthValid year month

-- | The year of a month.
yearOf :: Month -> Integer
yearOf (Month (Time.YearMonth year _)) = year

-- | The month within its year, from 1 to 12.
monthOfYear :: Month -> Int
monthOfYear (Month (Time.YearMonth _ month)) = month

-- | Moves a month forward, or backward when the count is negative.
addMonths :: Int -> Month -> Month
addMonths count (Month month) = Month (Time.addMonths (toInteger count) month)

-- | Counts the months up to another one. It is negative for a past month.
monthsUntil
  :: Month
  -- ^ the month where the count ends
  -> Month
  -- ^ the month where it starts
  -> Int
monthsUntil (Month end) (Month start) = fromInteger (Time.diffMonths end start)

-- | A month and the ones that follow it.
monthsFrom
  :: Int
  -- ^ how many months
  -> Month
  -- ^ the first one
  -> [Month]
monthsFrom count start = [addMonths offset start | offset <- [0 .. count - 1]]

-- | Reads a day such as @2026-04-15@, which must exist.
parseDate :: Text -> Maybe Date
parseDate text = case Text.splitOn "-" text of
  [year, month, day] -> do
    yearNumber <- digits 4 year
    monthNumber <- digits 2 month
    dayNumber <- digits 2 day
    makeDate yearNumber (fromInteger monthNumber) (fromInteger dayNumber)
  _ -> Nothing

-- | Writes a day as 'parseDate' reads it.
renderDate :: Date -> Text
renderDate date = renderMonth (monthOf date) <> "-" <> padded 2 (toInteger (dayOfMonth date))

-- | Builds a day of an accepted year.
makeDate
  :: Integer
  -- ^ the year
  -> Int
  -- ^ the month, from 1 to 12
  -> Int
  -- ^ the day of the month
  -> Maybe Date
makeDate year month day = Time.fromGregorianValid year month day >>= dateOf

-- | Accepts a day of the library of time, when its year is accepted.
dateOf :: Day -> Maybe Date
dateOf day = Date day <$ guard (firstYear <= year && year <= lastYear)
 where
  (year, _, _) = Time.toGregorian day

-- | The day as the library of time has it, the form that databases exchange.
toDay :: Date -> Day
toDay (Date day) = day

-- | The month that a day belongs to.
monthOf :: Date -> Month
monthOf (Date (Time.MonthDay month _)) = Month month

-- | The day within its month, from 1.
dayOfMonth :: Date -> Int
dayOfMonth (Date (Time.MonthDay _ day)) = day

-- | A day of a month. A day that the month does not have becomes the closest one.
dayIn
  :: Month
  -- ^ the month
  -> Int
  -- ^ the day wanted
  -> Date
dayIn (Month month) day = Date (Time.MonthDay month (max 1 (min day (Time.periodLength month))))

-- | Keeps the day of the month, or takes the last one when the target month is
-- shorter: January 31 plus one month is the last day of February.
addMonthsToDate :: Int -> Date -> Date
addMonthsToDate count date = dayIn (addMonths count (monthOf date)) (dayOfMonth date)

-- | Counts the days up to another one. It is negative for a past day.
daysUntil
  :: Date
  -- ^ the day where the count ends
  -> Date
  -- ^ the day where it starts
  -> Int
daysUntil (Date end) (Date start) = fromInteger (Time.diffDays end start)

-- | Reads a number that has exactly so many digits.
digits :: Int -> Text -> Maybe Integer
digits count text = do
  guard (Text.length text == count && Text.all isAsciiDigit text)
  either (const Nothing) (Just . fst) (Read.decimal text)
 where
  isAsciiDigit letter = isDigit letter && letter <= '9'

padded :: Int -> Integer -> Text
padded size number = Text.justifyRight size '0' (Text.show number)

instance FromJSON Month where
  parseJSON = withText "Month" $ maybe (fail "not a month such as 2026-04") pure . parseMonth

instance ToJSON Month where
  toJSON = toJSON . renderMonth
  toEncoding = toEncoding . renderMonth

instance ToJSONKey Month where
  toJSONKey = toJSONKeyText renderMonth

instance FromJSONKey Month where
  fromJSONKey = FromJSONKeyTextParser (maybe (fail "not a month such as 2026-04") pure . parseMonth)

instance FromHttpApiData Month where
  parseUrlPiece = maybe (Left "not a month such as 2026-04") Right . parseMonth

instance FromJSON Date where
  parseJSON = withText "Date" $ maybe (fail "not a day such as 2026-04-15") pure . parseDate

instance ToJSON Date where
  toJSON = toJSON . renderDate
  toEncoding = toEncoding . renderDate

instance FromHttpApiData Date where
  parseUrlPiece = maybe (Left "not a day such as 2026-04-15") Right . parseDate
