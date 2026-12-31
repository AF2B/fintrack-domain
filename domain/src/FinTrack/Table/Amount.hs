-- | Reads the amounts of money that people and banks write in a spreadsheet.
module FinTrack.Table.Amount
  ( Convention (..)
  , conventionOf
  , parse
  , looksGrouped
  )
where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (isDigit)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import FinTrack.Decimal qualified as Decimal
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Table.Sheet (Cell (..), Sheet (..), cellAt)

-- | What a dot or a comma with three digits after it means, as in @1.234@.
data Convention
  = -- | The dot separates thousands, as a Brazilian writes.
    DotGroups
  | -- | The comma separates thousands, as in English.
    CommaGroups
  deriving stock (Eq, Show)

-- | Learns from some columns how their amounts are written. Most amounts speak for
-- themselves, such as @1,234.56@; they decide for the few that do not, such as
-- @1,234@.
conventionOf
  :: [Int]
  -- ^ the columns with amounts, counted from 0
  -> Sheet
  -> Convention
conventionOf columns sheet
  | '.' `elem` separators && ',' `notElem` separators = CommaGroups
  | otherwise = DotGroups
 where
  separators = mapMaybe separatorOf (cellAt <$> columns <*> sheet.rows)
  separatorOf cell
    | cell.isNumber = Nothing
    | otherwise = decimalSeparator (unsigned cell.text).digits

-- | Reads the amount of a cell, negative when it is written @-1,00@, @(1,00)@ or
-- @1,00 D@, as banks do for a debit.
parse
  :: Convention
  -> Cell
  -> Maybe Cents
  -- ^ nothing when the cell has no amount, or one that is not a whole number of cents:
  -- nothing is rounded
parse convention cell
  | cell.isNumber = parseNumber cell.text
  | otherwise = do
      let amount = unsigned cell.text
      cents <- parseDigits convention amount.digits
      guard (cents <= Money.maximumAmount)
      pure (if amount.isNegative then Money.negate cents else cents)

-- | Reads a number that the file already holds as one. A program that keeps it as a
-- binary fraction adds some noise, which is accepted.
parseNumber :: Text -> Maybe Cents
parseNumber text = do
  reais <- Decimal.parse text
  let exact = toRational reais * centsPerReal
      rounded = Money.roundHalfAway exact
      cents = Money.cents rounded
  guard (Money.magnitude cents <= Money.maximumAmount)
  guard (abs (exact - fromInteger rounded) <= noise)
  pure cents
 where
  centsPerReal = 100
  noise = 1 / 1000

-- | An amount without its marks.
data Unsigned = Unsigned
  { digits :: Text
  , isNegative :: Bool
  }

-- | Takes out everything that is not a digit or a separator, and tells whether the
-- amount is negative.
unsigned :: Text -> Unsigned
unsigned =
  takeMinus
    . takeDirection
    . takeParentheses
    . replaceAll marks
    . replaceAll printedMinus
    . Text.toLower
    . Text.strip

-- | What is written around an amount and does not change it, except for the sign that
-- some banks put in parentheses.
marks :: [(Text, Text)]
marks =
  [ ("(-)", "-")
  , ("(+)", "")
  , ("r$", "")
  , ("brl", "")
  , ("+", "")
  , (" ", "")
  , ("\xa0", "")
  , ("\x202f", "")
  ]

-- | What a text editor writes for the minus: its own sign, an en dash or an em dash.
printedMinus :: [(Text, Text)]
printedMinus = [("\x2212", "-"), ("\x2013", "-"), ("\x2014", "-")]

replaceAll :: [(Text, Text)] -> Text -> Text
replaceAll changes text = foldl' (\current (old, new) -> Text.replace old new current) text changes

takeParentheses :: Text -> Unsigned
takeParentheses text = case Text.stripPrefix "(" text >>= Text.stripSuffix ")" of
  Just inner -> Unsigned{digits = inner, isNegative = True}
  Nothing -> Unsigned{digits = text, isNegative = False}

-- | Written after an amount to tell a debit from a credit; true is a debit. The
-- longest ones come first.
directionMarks :: [(Text, Bool)]
directionMarks = [("db", True), ("dr", True), ("cr", False), ("d", True), ("-", True), ("c", False)]

takeDirection :: Unsigned -> Unsigned
takeDirection amount = fromMaybe amount (listToMaybe (mapMaybe without directionMarks))
 where
  without (mark, isDebit) = do
    digits <- Text.stripSuffix mark amount.digits
    pure Unsigned{digits, isNegative = amount.isNegative || isDebit}

takeMinus :: Unsigned -> Unsigned
takeMinus amount = case Text.stripPrefix "-" amount.digits of
  Just digits -> Unsigned{digits, isNegative = True}
  Nothing -> amount

-- | Reads an amount whose sign was taken out.
parseDigits :: Convention -> Text -> Maybe Cents
parseDigits convention text = do
  let separator = decimalSeparator text
  guard (isJust separator || not (looksGrouped text) || groupMark convention `Text.elem` text)
  let (wholePart, fraction) = maybe (text, "") (`splitAtLast` text) separator
  reais <- joinGroups (if Text.null wholePart && not (Text.null fraction) then "0" else wholePart)
  cents <- twoPlaces fraction
  guard (Text.length reais <= maximumDigits)
  either (const Nothing) (Just . Money.cents . fst) (Read.decimal (reais <> cents))
 where
  maximumDigits = 16

groupMark :: Convention -> Char
groupMark = \case
  DotGroups -> '.'
  CommaGroups -> ','

splitAtLast :: Char -> Text -> (Text, Text)
splitAtLast separator text = (Text.dropEnd 1 before, after)
 where
  (before, after) = Text.breakOnEnd (Text.singleton separator) text

-- | Exactly two digits of cents. More places are fine as long as they add nothing:
-- @10,5000@.
twoPlaces :: Text -> Maybe Text
twoPlaces fraction = do
  guard (areDigits fraction && Text.all (== '0') (Text.drop 2 fraction))
  pure (Text.justifyLeft 2 '0' (Text.take 2 fraction))

-- | The separator of the cents; nothing when there is none, or when it cannot be told
-- from a separator of thousands.
decimalSeparator :: Text -> Maybe Char
decimalSeparator text = do
  separator <- Text.find isSeparator (Text.reverse text)
  let hasBoth = Text.any (== '.') text && Text.any (== ',') text
      isRepeated = Text.count (Text.singleton separator) text > 1
  guard (not isRepeated && (hasBoth || not (looksGrouped text)))
  pure separator

isSeparator :: Char -> Bool
isSeparator letter = letter == '.' || letter == ','

groupSize :: Int
groupSize = 3

-- | Tells an amount with one separator and three digits after it, such as @1.234@. It
-- may be a thousand, or one with three decimal places.
looksGrouped :: Text -> Bool
looksGrouped text =
  not (Text.null before)
    && Text.length before <= groupSize
    && not ("0" `Text.isPrefixOf` before)
    && Text.length after == groupSize
    && areDigits before
    && areDigits after
 where
  unsignedText = fromMaybe text (Text.stripPrefix "-" text)
  (before, rest) = Text.break isSeparator unsignedText
  after = Text.drop 1 rest

-- | Takes out the separators of thousands, which must be in the right places and all
-- the same.
joinGroups :: Text -> Maybe Text
joinGroups text = plain <|> grouped
 where
  plain = text <$ guard (not (Text.null text) && areDigits text)
  grouped = do
    mark <- Text.find isSeparator text
    (first, others) <- unconsList (Text.splitOn (Text.singleton mark) text)
    guard (not (Text.null first) && Text.length first <= groupSize && areDigits first)
    guard (all (\group -> Text.length group == groupSize && areDigits group) others)
    pure (Text.concat (first : others))
  unconsList = \case
    [] -> Nothing
    first : others -> Just (first, others)

areDigits :: Text -> Bool
areDigits = Text.all (\letter -> isDigit letter && letter <= '9')
