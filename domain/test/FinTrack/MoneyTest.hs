module FinTrack.MoneyTest (tests) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Money (BasisPoints (..), DecimalError (..))
import FinTrack.Money qualified as Money
import Hedgehog (Property, annotateShow, assert, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "money"
    [ testCase "the last part takes the difference" $
        Money.split 3 (Money.cents 10000) @?= Just (map Money.cents [3333, 3333, 3334])
    , testCase "no part is empty" $ for_ [-1, 0, 3] $ \parts -> Money.split parts (Money.cents 2) @?= Nothing
    , testCase "a Brazilian reads the amount" $ for_ rendered $ \(amount, text) -> Money.render (Money.cents amount) @?= text
    , testCase "half a cent goes away from zero" $ for_ accepted $ \(text, amount) -> Money.parseDecimal text @?= Right (Money.cents amount)
    , testCase "what is not a decimal is refused" $ for_ notDecimal $ \text -> Money.parseDecimal text @?= Left InvalidDecimal
    , testCase "above the limit is refused" $ for_ ["1000000000.01", "-1e300"] $ \text -> Money.parseDecimal text @?= Left OutOfRange
    , testCase "a proportion is rounded to the nearest" $ for_ shares $ \(part, whole, points) -> Money.share (Money.cents part) (Money.cents whole) @?= BasisPoints points
    , testProperty "the parts add up to the total" partsKeepTheTotal
    , testProperty "an accepted decimal respects the limit" decimalsStayInRange
    ]

rendered :: [(Integer, Text)]
rendered =
  [ (0, "R$ 0,00")
  , (5, "R$ 0,05")
  , (123456, "R$ 1.234,56")
  , (-100000000, "-R$ 1.000.000,00")
  , (10 ^ (20 :: Int), "R$ 1.000.000.000.000.000.000,00")
  ]

accepted :: [(Text, Integer)]
accepted =
  [ ("1500.0", 150000)
  , ("33.333333333333336", 3333)
  , ("0.005", 1)
  , ("-0.005", -1)
  , ("0.00499999", 0)
  , ("1.5e3", 150000)
  , ("1000000000", 100_000_000_000)
  ]

notDecimal :: [Text]
notDecimal = ["", "abc", "1,50", "NaN", "Inf", "0x10", "1/3", "1e999999999", ".", "-", "1e", "٣"]

shares :: [(Integer, Integer, Integer)]
shares =
  [ (1, 3, 3333)
  , (2, 3, 6667)
  , (550, 500, 11000)
  , (10 ^ (30 :: Int), 10 ^ (30 :: Int), 10000)
  , (10, 0, 0)
  , (-10, 5, 0)
  ]

partsKeepTheTotal :: Property
partsKeepTheTotal = property $ do
  parts <- forAll $ Gen.int (Range.linear 1 420)
  amount <- forAll $ Gen.integral (Range.linear (toInteger parts) (10 ^ (15 :: Int)))
  split <- evalMaybe (Money.split parts (Money.cents amount))
  length split === parts
  Money.total split === Money.cents amount
  assert (all (> Money.zero) split)
  annotateShow split
  assert (Money.subtract (minimum split) (maximum split) < Money.cents (toInteger parts))

decimalsStayInRange :: Property
decimalsStayInRange = property $ do
  text <- forAll $ Gen.text (Range.linear 0 30) (Gen.element ("0123456789.eE+-" :: String))
  case Money.parseDecimal text of
    Left _ -> pure ()
    Right amount -> assert (Money.magnitude amount <= Money.maximumAmount && not (Text.null text))
