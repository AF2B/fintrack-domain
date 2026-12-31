module FinTrack.Table.DateTest (tests) where

import Data.Foldable (for_)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Calendar (Day, fromGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Table.Build (column, numeric, written)
import FinTrack.Table.Date qualified as Date
import FinTrack.Table.Name qualified as Name
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "dates of a spreadsheet"
    [ testCase "every way that people write" $ for_ fifthOfApril $ \text -> assertEqual (show text) (Just "2026-04-05") (day text)
    , testCase "the first day has an ordinal" $ for_ ["1º/04/2026", "1º de abril de 2026", "1° de abril de 2026"] $ \text -> day text @?= Just "2026-04-01"
    , testCase "the day of the week says nothing new" $ for_ (zip (cycle [6 .. 12 :: Int]) weekdays) $ \(number, name) ->
        assertEqual
          (show name)
          (Just ("2026-04-" <> Text.justifyRight 2 '0' (Text.show number)))
          (day (name <> ", " <> Text.show number <> " de abril de 2026"))
    , testCase "what is not a date is refused" $ for_ notDates $ \text -> assertEqual (show text) Nothing (day text)
    , testCase "a number is a day of Excel" $ do
        rendered (Date.parse Date.brazilian (numeric "46117")) @?= Just "2026-04-05"
        rendered (Date.parse Date.brazilian (numeric "46117.75")) @?= Just "2026-04-05"
        rendered (Date.parse Date.brazilian (numeric "3000000")) @?= Nothing
        rendered (Date.parse Date.brazilian (numeric "-1")) @?= Nothing
    , testCase "the column tells what comes first" $ do
        firstOf ["04/05/2026"] @?= Just "2026-05-04"
        firstOf ["04/05/2026", "04/15/2026"] @?= Just "2026-04-05"
        firstOf ["04/05/2026", "04/15/2026", "15/04/2026"] @?= Just "2026-05-04"
    , testCase "a month alone, or of a date" $ do
        for_ ["2026-04", "04/2026", "4/26", "abr/2026", "Abril de 2026", "2026-04-15", "15/04/2026"] $ \text -> month text @?= Just "2026-04"
        for_ ["", "2026", "13/2026", "2026-13", "abril"] $ \text -> month text @?= Nothing
    , testCase "every accepted day reads back, in each order" $ for_ layouts $ \(layout, evidence) ->
        find (not . readsBack (Date.conventionOf 0 (column [evidence])) layout) everyDay @?= Nothing
    , testCase "names are compared without accents, marks and parentheses"
        $ for_
          [ ("Valor (R$)", "valor")
          , (" VALOR: ", "valor")
          , ("Descrição", "descricao")
          , ("Data_Mov.", "data mov")
          , ("(", "")
          ]
        $ \(name, folded) -> Name.fold name @?= folded
    ]
 where
  day = rendered . Date.parse Date.brazilian . written
  month = fmap Calendar.renderMonth . Date.parseMonth Date.brazilian . written
  rendered = fmap Calendar.renderDate
  firstOf values =
    rendered (Date.parse (Date.conventionOf 0 (column values)) (written (Text.concat (take 1 values))))

fifthOfApril :: [Text]
fifthOfApril =
  [ "2026-04-05"
  , "2026/04/05"
  , "2026-04-05T10:30:00Z"
  , "2026-04-05 10:30"
  , "20260405"
  , "05/04/2026"
  , "5/4/2026"
  , "05/04/26"
  ]
    <> [ "05-04-2026"
       , "05.04.2026"
       , "05/04/2026 10:30:15"
       , "05/abr/2026"
       , "5 abr 2026"
       , "5 de abril de 2026"
       , "Apr 5, 2026"
       , "5 April 2026"
       ]
    <> [ "domingo, 5 de abril de 2026"
       , "Dom 05/04/2026"
       , "05/04/2026 (dom)"
       , "Sunday, April 5, 2026"
       , "05/04/2026 às 10:30"
       ]
    <> ["5 de abril de 2026 às 10:30", "05/04/2026 10h30", "05/04/2026 às 10h"]

notDates :: [Text]
notDates =
  [ ""
  , "Total"
  , "31/02/2026"
  , "2026-13-01"
  , "04/15/2026"
  , "05/04"
  , "1/1/1"
  , "10:30"
  , "5 xyz 2026"
  , "46117"
  , "Sexto 05/04/2026"
  , ":"
  , "1::"
  ]

weekdays :: [Text]
weekdays =
  ["segunda-feira", "terça-feira", "quarta-feira", "quinta-feira", "SEXTA-FEIRA", "sábado", "domingo"]
    <> ["seg", "ter", "qua", "qui", "sex", "sáb", "dom", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"]

layouts :: [(String, Text)]
layouts = [("%d/%m/%Y", "31/01/2026"), ("%m/%d/%Y", "01/31/2026"), ("%Y-%m-%d", ""), ("%-d/%b/%Y", "")]

everyDay :: [Day]
everyDay = [fromGregorian 1900 1 1 .. fromGregorian 2200 12 31]

readsBack :: Date.Convention -> String -> Day -> Bool
readsBack convention layout day =
  fmap
    Calendar.toDay
    (Date.parse convention (written (Text.pack (formatTime defaultTimeLocale layout day))))
    == Just day
