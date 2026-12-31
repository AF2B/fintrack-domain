-- | Amounts of money in cents, so that no value is ever rounded by accident.
module FinTrack.Money
  ( -- * Amounts
    Cents
  , cents
  , toInteger
  , zero
  , maximumAmount
  , total
  , subtract
  , negate
  , magnitude
  , times

    -- * Dividing
  , split

    -- * Text
  , render
  , DecimalError (..)
  , parseDecimal
  , roundHalfAway

    -- * Proportions
  , BasisPoints (..)
  , whole
  , share
  )
where

import Data.Aeson (FromJSON, ToJSON)
import Data.Foldable (fold)
import Data.Monoid (Sum (..))
import Data.Scientific qualified as Scientific
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Decimal qualified as Decimal
import Prelude hiding (negate, subtract, toInteger)
import Prelude qualified

-- | An amount of money in cents of real. It is unbounded: an 'Int' would wrap
-- silently.
newtype Cents = Cents Integer
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON, ToJSON)
  deriving (Semigroup, Monoid) via (Sum Integer)

-- | Counts cents.
cents :: Integer -> Cents
cents = Cents

-- | The number of cents, for a database or a file.
toInteger :: Cents -> Integer
toInteger (Cents amount) = amount

-- | No money.
zero :: Cents
zero = Cents 0

-- | The largest amount one entry may carry: one billion reais.
maximumAmount :: Cents
maximumAmount = Cents 100_000_000_000

-- | Adds up amounts.
total :: (Foldable list) => list Cents -> Cents
total = fold

-- | The difference between two amounts.
subtract
  :: Cents
  -- ^ what is taken out
  -> Cents
  -- ^ where it is taken from
  -> Cents
subtract (Cents taken) (Cents amount) = Cents (amount - taken)

-- | Changes money that comes in into money that goes out.
negate :: Cents -> Cents
negate (Cents amount) = Cents (Prelude.negate amount)

-- | The amount without its sign.
magnitude :: Cents -> Cents
magnitude (Cents amount) = Cents (abs amount)

-- | The same amount, a number of times.
times :: Int -> Cents -> Cents
times count (Cents amount) = Cents (Prelude.toInteger count * amount)

-- | Divides an amount into parts whose sum is exactly the original. Every part is
-- rounded down and the last one takes the difference.
split
  :: Int
  -- ^ number of parts, at least 1 and at most one per cent
  -> Cents
  -- ^ the amount to divide
  -> Maybe [Cents]
  -- ^ nothing when some part would be zero
split parts (Cents amount)
  | parts < 1 || amount < Prelude.toInteger parts = Nothing
  | otherwise = Just (replicate others (Cents part) <> [Cents remainder])
 where
  others = parts - 1
  part = amount `div` Prelude.toInteger parts
  remainder = amount - part * Prelude.toInteger others

centsPerReal :: Integer
centsPerReal = 100

digitsPerGroup :: Int
digitsPerGroup = 3

-- | Writes the amount for a Brazilian reader: @R$ 1.234,56@.
render :: Cents -> Text
render (Cents amount) = sign <> "R$ " <> grouped <> "," <> Text.justifyRight 2 '0' (Text.show rest)
 where
  sign = if amount < 0 then "-" else ""
  (reais, rest) = abs amount `divMod` centsPerReal
  grouped = Text.intercalate "." (groupsOf digitsPerGroup (Text.show reais))

-- | Divides a text into groups, counted from the end.
groupsOf :: Int -> Text -> [Text]
groupsOf size = reverse . go
 where
  go text
    | Text.compareLength text size /= GT = [text]
    | otherwise = Text.takeEnd size text : go (Text.dropEnd size text)

-- | Why a decimal text is not an amount.
data DecimalError
  = -- | It is not a number.
    InvalidDecimal
  | -- | It is above 'maximumAmount'.
    OutOfRange
  deriving stock (Eq, Show)

-- | Converts a decimal number of reais, such as @33.335@, rounding half a cent away
-- from zero. It exists for files written with decimals.
parseDecimal
  :: Text
  -- ^ number with @.@ as the decimal separator; an exponent is accepted
  -> Either DecimalError Cents
parseDecimal text = case Decimal.parse text of
  Nothing -> Left InvalidDecimal
  Just reais
    | abs reais > largest -> Left OutOfRange
    | otherwise -> Right (Cents (roundHalfAway (toRational reais * fromInteger centsPerReal)))
 where
  largest = Scientific.scientific (toInteger maximumAmount `div` centsPerReal) 0

-- | Rounds to the nearest integer; exactly half goes away from zero.
roundHalfAway :: Rational -> Integer
roundHalfAway number
  | number < 0 = Prelude.negate (roundHalfAway (Prelude.negate number))
  | otherwise = floor (number + 1 / 2)

-- | A proportion: 10,000 is 100%.
newtype BasisPoints = BasisPoints Integer
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON, ToJSON)

-- | The proportion of the total: 100%.
whole :: BasisPoints
whole = BasisPoints 10_000

-- | How much of the whole the part is, rounded to the nearest basis point. It is zero
-- when either value is not positive.
share
  :: Cents
  -- ^ amount being measured; it may exceed the whole
  -> Cents
  -- ^ amount that means 100%
  -> BasisPoints
share (Cents part) (Cents all')
  | part <= 0 || all' <= 0 = BasisPoints 0
  | otherwise = BasisPoints ((part * points + all' `div` 2) `div` all')
 where
  BasisPoints points = whole
