module FinTrack.Table.AmountTest (tests) where

import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Money qualified as Money
import FinTrack.Table.Amount (Convention (..))
import FinTrack.Table.Amount qualified as Amount
import FinTrack.Table.Build (column, numeric, written)
import Hedgehog (Property, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "amounts of a spreadsheet"
    [ testCase "every way that people write" $ for_ accepted $ \(text, amount) -> assertEqual (show text) (Just (Money.cents amount)) (Amount.parse DotGroups (written text))
    , testCase "what is unclear is refused" $ for_ refused $ \text -> assertEqual (show text) Nothing (Amount.parse DotGroups (written text))
    , testCase "a number is never rounded" $ do
        for_ [("1234.56", 123456), ("0.30000000000000004", 30), ("-1.5E+3", -150000)] $ \(text, amount) -> Amount.parse DotGroups (numeric text) @?= Just (Money.cents amount)
        for_ ["1.234", "1.005", "1e30", "NaN", "1e999999999"] $ \text -> Amount.parse DotGroups (numeric text) @?= Nothing
    , testCase "the column tells what a comma means" $ do
        Amount.conventionOf [0] (column ["1,234", "10.50"]) @?= CommaGroups
        Amount.conventionOf [0] (column ["1,234", "10.50", "10,50"]) @?= DotGroups
        Amount.parse CommaGroups (written "1,234") @?= Just (Money.cents 123400)
        Amount.parse CommaGroups (written "1.234") @?= Nothing
        Amount.parse DotGroups (written "1,234") @?= Nothing
    , testProperty "every way of writing gives back the same cents" writtenReadsBack
    , testProperty "an accepted amount respects the limit" staysInRange
    ]

accepted :: [(Text, Integer)]
accepted =
  [("10", 1000), ("10,5", 1050), ("10,50", 1050), ("10.50", 1050), ("0,01", 1), ("0.5", 50)]
    <> [ ("1.234", 123400)
       , ("1.234,56", 123456)
       , ("1,234.56", 123456)
       , ("1.234.567", 123456700)
       , ("1.234.567,89", 123456789)
       ]
    <> [ ("R$ 1.234,56", 123456)
       , ("R$\xa0\&10,50", 1050)
       , ("10,5000", 1050)
       , ("+10,50", 1050)
       , (",50", 50)
       , (".5", 50)
       , ("R$ ,05", 5)
       ]
    <> [ ("-10,50", -1050)
       , ("- R$ 10,50", -1050)
       , ("R$ -10,50", -1050)
       , ("(10,50)", -1050)
       , ("10,50-", -1050)
       , ("-,50", -50)
       ]
    <> [("(R$ 10,50)", -1050), ("R$ (10,50)", -1050), ("BRL (1.234,56)", -123456)]
    <> [ ("\x2212\&10,50", -1050)
       , ("\x2013\&10,50", -1050)
       , ("\x2014 10,50", -1050)
       , ("10,50\x2013", -1050)
       ]
    <> [ ("10,50 D", -1050)
       , ("10,50 C", 1050)
       , ("10,50 (-)", -1050)
       , ("10,50 (+)", 1050)
       , ("10,50 DB", -1050)
       , ("10,50DR", -1050)
       , ("10,50 CR", 1050)
       ]

refused :: [Text]
refused =
  [ ""
  , "-"
  , "R$"
  , "abc"
  , "10,505"
  , "1,234"
  , "1.23.456"
  , "12.34,56"
  , "1.234,567"
  , "1,2,3"
  , "."
  , ","
  , "-,"
  , ",505"
  ]
    <> ["1e3", "10,50x", "99999999999999999999", "1000000000,01", "D", "()"]

writtenReadsBack :: Property
writtenReadsBack = property $ do
  amount <-
    forAll $ Money.cents <$> Gen.integral (Range.linearFrom 0 (-100_000_000_000) 100_000_000_000)
  let brazilian = Money.render amount
      english = Text.map swapSeparators brazilian
      plain = Text.filter (/= '.') brazilian
  for_ [brazilian, english, plain] $ \text -> Amount.parse DotGroups (written text) === Just amount
 where
  swapSeparators = \case
    '.' -> ','
    ',' -> '.'
    letter -> letter

staysInRange :: Property
staysInRange = property $ do
  text <- forAll $ Gen.text (Range.linear 0 24) (Gen.element ("0123456789.,-()eERr$ dDcC" :: String))
  cell <- forAll $ Gen.element [written text, numeric text]
  assert (maybe True ((<= Money.maximumAmount) . Money.magnitude) (Amount.parse DotGroups cell))
