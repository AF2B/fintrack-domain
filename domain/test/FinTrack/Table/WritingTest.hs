module FinTrack.Table.WritingTest (tests) where

import Data.ByteString.Lazy qualified as LazyBytes
import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Vector qualified as Vector
import FinTrack.Calendar qualified as Calendar
import FinTrack.Money qualified as Money
import FinTrack.Table (Cell (..), Row (..), Sheet (..), TableError, readSheets)
import FinTrack.Table.Amount qualified as Amount
import FinTrack.Table.Date qualified as Date
import FinTrack.Table.Writing (CellOut (..), SheetOut (..), workbook)
import Hedgehog (Property, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "files of Excel that are written"
    [ testCase "the sheets keep their names, their order and their lines" $ do
        sheets <-
          either
            (assertFailure . show)
            pure
            (written [SheetOut "Um & \"dois\"" [10] [[Heading "Nome"], [], [Count 7]], SheetOut "Vazia" [] []])
        [(sheet.name, [(row.number, map (.text) (toList row.cells)) | row <- sheet.rows]) | sheet <- sheets]
          @?= [("Um & \"dois\"", [(1, ["Nome"]), (3, ["7"])]), ("Vazia", [])]
    , testCase "what a file cannot hold is left out" $ do
        sheets <-
          either (assertFailure . show) pure (written [SheetOut "A" [] [[Label "a\x07\&b\x0\&c\xFFFF"]]])
        concatMap (map (.text) . concatMap (toList . (.cells)) . (.rows)) sheets @?= ["abc"]
    , testProperty "every text comes back" everyText
    , testProperty "every amount and every day come back" everyValue
    ]

written :: [SheetOut] -> Either TableError [Sheet]
written = readSheets . LazyBytes.toStrict . workbook

everyText :: Property
everyText = property $ do
  text <-
    forAll (Gen.text (Range.linear 1 30) (Gen.filter (`notElem` ['\xFFFE', '\xFFFF']) Gen.unicode))
  let visible = Text.strip (Text.filter (\letter -> letter >= ' ' || letter `elem` ['\t', '\n', '\r']) text)
  sheets <- evalEither (written [SheetOut "A" [] [[Label ("x" <> visible <> "x"), Label "end"]]])
  map (map (map (.text) . toList . (.cells)) . (.rows)) sheets
    === [[["x" <> visible <> "x", "end" :: Text]]]

everyValue :: Property
everyValue = property $ do
  amount <- forAll (Gen.integral (Range.linearFrom 0 (-99_999_999_999) 99_999_999_999))
  year <- forAll (Gen.integral (Range.linearFrom 2026 1901 2199))
  month <- forAll (Gen.int (Range.constant 1 12))
  day <- forAll (Gen.int (Range.constant 1 28))
  let date = Calendar.makeDate year month day
  sheets <-
    evalEither (written [SheetOut "A" [] [Amount (Money.cents amount) : map Day (toList date)]])
  let cells = concatMap (concatMap (toList . (.cells)) . (.rows)) sheets
      cellsOf = Vector.fromList cells
  mapMaybe (Amount.parse Amount.DotGroups) (toList (Vector.take 1 cellsOf)) === [Money.cents amount]
  mapMaybe (Date.parse Date.brazilian) (toList (Vector.drop 1 cellsOf)) === toList date
