module FinTrack.CategoryTest (tests) where

import Data.Foldable (for_)
import Data.List (nub)
import FinTrack.Category (Category (..), Info (..))
import FinTrack.Category qualified as Category
import FinTrack.Direction qualified as Direction
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "category and direction"
    [ testCase "every built-in category reads back" $
        for_ [minBound .. maxBound] $
          \builtin -> Category.parse (Category.code (Builtin builtin)) @?= Just (Builtin builtin)
    , testCase "no two categories share a code or a label" $ do
        length (nub (map (Category.code . (.category)) Category.builtins)) @?= 22
        length (nub (map (.label) Category.builtins)) @?= 22
    , testCase "a custom category reads back" $
        fmap Category.code (Category.parse "custom-6f2c1f0e-8f0b-4c39-9d5e-0a1b2c3d4e5f")
          @?= Just "custom-6f2c1f0e-8f0b-4c39-9d5e-0a1b2c3d4e5f"
    , testCase "an unknown category is refused" $ for_ ["", "Moradia", "custom-", "custom-x"] $ \text -> Category.parse text @?= Nothing
    , testCase "every direction reads back" $ for_ [minBound .. maxBound] $ \direction -> do
        Direction.parse (Direction.code direction) @?= Just direction
        Direction.parseLabel (Direction.label direction) @?= Just direction
    ]
