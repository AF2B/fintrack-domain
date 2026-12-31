-- | Checks the vocabulary of the services: money, dates, categories and spreadsheets.
module Main (main) where

import FinTrack.CalendarTest qualified
import FinTrack.CategoryTest qualified
import FinTrack.MoneyTest qualified
import FinTrack.Table.AmountTest qualified
import FinTrack.Table.DateTest qualified
import FinTrack.Table.StatementTest qualified
import FinTrack.Table.TextTest qualified
import FinTrack.Table.WorkbookTest qualified
import FinTrack.Table.WritingTest qualified
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main =
  defaultMain $
    testGroup
      "fintrack-domain"
      [ FinTrack.MoneyTest.tests
      , FinTrack.CalendarTest.tests
      , FinTrack.CategoryTest.tests
      , FinTrack.Table.AmountTest.tests
      , FinTrack.Table.DateTest.tests
      , FinTrack.Table.TextTest.tests
      , FinTrack.Table.StatementTest.tests
      , FinTrack.Table.WorkbookTest.tests
      , FinTrack.Table.WritingTest.tests
      ]
