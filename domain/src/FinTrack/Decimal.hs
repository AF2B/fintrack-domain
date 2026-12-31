-- | Decimal numbers written as text, read exactly.
module FinTrack.Decimal
  ( parse
  , render
  )
where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Scientific (Scientific, scientific)
import Data.Scientific qualified as Scientific
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read

-- | Longer than any number a person or a program writes for money.
maximumLength :: Int
maximumLength = 400

-- | The size of the exponents accepted: a 64-bit float has none beyond it. A larger
-- one would exhaust the memory when the number becomes digits.
maximumExponent :: Int
maximumExponent = 400

-- | Reads a number such as @33.335@, @-1.5e3@ or @.5@, with @.@ as the separator.
parse
  :: Text
  -- ^ the number, without spaces and without thousands
  -> Maybe Scientific
  -- ^ nothing for any other form, or for an exponent that no program writes
parse text = do
  guard (Text.compareLength text maximumLength /= GT)
  let (negative, unsigned) = takeSign text
      (mantissa, exponentPart) = Text.break (`elem` ['e', 'E']) unsigned
      (whole, fractionPart) = Text.break (== '.') mantissa
      fraction = Text.drop 1 fractionPart
      digits = whole <> fraction
  guard (not (Text.null digits) && Text.all isAsciiDigit digits)
  shift <- if Text.null exponentPart then Just 0 else parseExponent (Text.drop 1 exponentPart)
  let magnitude = scientific (digitsToInteger digits) (shift - Text.length fraction)
  pure (if negative then negate magnitude else magnitude)

-- | Writes a number without an exponent and without zeros that add nothing.
render
  :: Scientific
  -- ^ the number to write
  -> Text
render number = fromMaybe written (Text.stripSuffix ".0" written)
 where
  written = Text.pack (Scientific.formatScientific Scientific.Fixed Nothing number)

parseExponent :: Text -> Maybe Int
parseExponent text = do
  let (negative, digits) = takeSign text
  guard (not (Text.null digits) && Text.all isAsciiDigit digits)
  let size = digitsToInteger digits
  guard (size <= toInteger maximumExponent)
  pure (fromInteger (if negative then negate size else size))

takeSign :: Text -> (Bool, Text)
takeSign text = case Text.uncons text of
  Just ('-', rest) -> (True, rest)
  Just ('+', rest) -> (False, rest)
  _ -> (False, text)

digitsToInteger :: Text -> Integer
digitsToInteger = either (const 0) fst . Read.decimal

isAsciiDigit :: Char -> Bool
isAsciiDigit letter = isDigit letter && letter <= '9'
