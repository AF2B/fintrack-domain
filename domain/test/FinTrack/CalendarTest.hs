module FinTrack.CalendarTest (tests) where

import Data.Aeson (decode, encode)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Time.Calendar (Day (..), fromGregorian)
import FinTrack.Calendar qualified as Calendar
import Hedgehog (Property, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "calendar"
    [ testCase "a day that does not exist becomes the last one of the month" $
        for_ moved $
          \(from, count, to) -> Calendar.renderDate . Calendar.addMonthsToDate count <$> Calendar.parseDate from @?= Just to
    , testCase "months cross the year" $ do
        Calendar.renderMonth . Calendar.addMonths 9 <$> april @?= Just "2027-01"
        Calendar.renderMonth . Calendar.addMonths (-4) <$> april @?= Just "2025-12"
        (Calendar.monthsUntil <$> Calendar.parseMonth "2026-12" <*> april) @?= Just 8
        (Calendar.monthsUntil <$> Calendar.parseMonth "2025-12" <*> april) @?= Just (-4)
        Calendar.renderDate . (`Calendar.dayIn` 31) <$> april @?= Just "2026-04-30"
        Calendar.renderDate . (`Calendar.dayIn` 0) <$> april @?= Just "2026-04-01"
    , testCase "text that is not a day is refused"
        $ for_
          [ ""
          , "2026-02-30"
          , "2026-4-1"
          , "0001-01-01"
          , "2026-01-01x"
          , "2201-01-01"
          , " 2026-01-01"
          , "2026-00-10"
          ]
        $ \text -> Calendar.parseDate text @?= Nothing
    , testCase "text that is not a month is refused" $
        for_ ["", "2026-13", "2026-04-01", "9999-01", "2026-4", "1899-12"] $
          \text -> Calendar.parseMonth text @?= Nothing
    , testCase "JSON holds the same text" $
        encode (Calendar.parseDate "2026-04-15", april) @?= "[\"2026-04-15\",\"2026-04\"]"
    , testCase "JSON refuses a day that does not exist" $
        (decode "[\"2026-02-30\"]" :: Maybe [Calendar.Date]) @?= Nothing
    , testProperty "every accepted day reads back" dayRoundTrip
    ]
 where
  april = Calendar.parseMonth "2026-04"

moved :: [(Text, Int, Text)]
moved =
  [ ("2026-04-15", 1, "2026-05-15")
  , ("2026-01-31", 1, "2026-02-28")
  , ("2028-01-31", 1, "2028-02-29")
  , ("2026-01-31", 2, "2026-03-31")
  , ("2026-12-31", 1, "2027-01-31")
  , ("2026-03-31", -1, "2026-02-28")
  ]

dayRoundTrip :: Property
dayRoundTrip = property $ do
  day <-
    forAll $
      Gen.integral
        ( Range.linear
            (toModifiedJulianDay (fromGregorian 1900 1 1))
            (toModifiedJulianDay (fromGregorian 2200 12 31))
        )
  date <- evalMaybe (Calendar.dateOf (ModifiedJulianDay day))
  Calendar.parseDate (Calendar.renderDate date) === Just date
