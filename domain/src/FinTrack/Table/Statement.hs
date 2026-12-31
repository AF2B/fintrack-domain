-- | Reads an OFX file, which a bank exports for a financial program: a list of
-- transactions between tags, which the first version of the format never closes.
module FinTrack.Table.Statement
  ( isStatement
  , readSheets
  )
where

import Control.Monad (foldM)
import Data.Char (isAsciiUpper, toLower)
import Data.Either (fromRight)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Decimal qualified as Decimal
import FinTrack.Table.Entity qualified as Entity
import FinTrack.Table.Sheet

-- | Tells whether a text is an OFX file. The root may have attributes.
isStatement :: Text -> Bool
isStatement text = Text.any (`elem` ['>', ' ', '\t', '\r', '\n']) (Text.take 1 (Text.drop (Text.length mark) found))
 where
  mark = "<ofx"
  -- Far above what comes before the mark.
  (_, found) = Text.breakOn mark (lowerTags (Text.take 4096 text))

-- | Reads the transactions as a sheet that a person could have written.
readSheets :: Text -> Either TableError [Sheet]
readSheets text = sheetsOf . fst <$> foldM add (noTransactions, 1) (transactionsOf text)
 where
  noTransactions = fromRight noSheets (addRow 1 header (openSheet "" False noSheets))
  signs = if hasNegativeAmount text then BySign else ByType
  -- Some files have everything in one line.
  add (builder, last') transaction = do
    cells <- cellsOf signs transaction.body
    let line = max transaction.line (last' + 1)
    (,line) <$> addRow line cells builder

-- | The columns, named as a person would. The two last ones keep the direction.
header :: [Cell]
header = map textCell ["Data", "Descrição", "Entrada", "Saída"]

data Transaction = Transaction
  { line :: Int
  , body :: Text
  }

-- | The text of each transaction. Some banks forget to end them, so the start of the
-- next one, or the end of the list, ends it too.
transactionsOf :: Text -> [Transaction]
transactionsOf text = go 1 text (lowerTags text)
 where
  startMark = "<stmttrn>"
  -- "lower" always has the size of "current", so a position in one is the same in the
  -- other.
  go line current lower
    | Text.null found = []
    | otherwise =
        Transaction{line = start, body}
          : go (start + Text.count "\n" body) (Text.drop size rest) (Text.drop size lowerRest)
   where
    (before, found) = Text.breakOn startMark lower
    start = line + Text.count "\n" before
    offset = Text.length before + Text.length startMark
    rest = Text.drop offset current
    lowerRest = Text.drop (Text.length startMark) found
    size =
      minimum
        [ Text.length (fst (Text.breakOn mark lowerRest))
        | mark <- ["</stmttrn>", startMark, "</banktranlist>"]
        ]
    body = Text.take size rest

-- | Changes only the letters of the tags, and never the size of the text.
lowerTags :: Text -> Text
lowerTags = Text.map (\letter -> if isAsciiUpper letter then toLower letter else letter)

-- | How a file tells what comes in from what goes out.
data Signs
  = -- | What goes out is negative, as the format asks.
    BySign
  | -- | No amount has a sign: the type of the transaction tells it.
    ByType
  deriving stock (Eq)

hasNegativeAmount :: Text -> Bool
hasNegativeAmount = any (("-" `Text.isPrefixOf`) . Text.stripStart) . Text.splitOn "<trnamt>" . lowerTags

cellsOf :: Signs -> Text -> Either TableError [Cell]
cellsOf signs body = do
  amount <- amountIn (tagValue "trnamt" body)
  let isExpense =
        "-" `Text.isPrefixOf` amount
          || (signs == ByType && Text.toUpper (tagValue "trntype" body) `Set.member` debitTypes)
      quantity = numberCell (Text.dropWhile (`elem` ['+', '-']) amount)
  pure $
    [textCell (Text.take (Text.length "20260410") (tagValue "dtposted" body)), textCell (nameIn body)]
      <> (if isExpense then [emptyCell, quantity] else [quantity, emptyCell])

-- | The types of a transaction that take money out, by the specification of the format.
debitTypes :: Set Text
debitTypes =
  Set.fromList
    ["DEBIT", "PAYMENT", "CHECK", "ATM", "POS", "CASH", "FEE", "SRVCHG", "DIRECTDEBIT", "REPEATPMT"]

-- | Joins the name and the note of a transaction, unless one repeats the other.
nameIn :: Text -> Text
nameIn body
  | Text.null joined = "Sem descrição"
  | otherwise = joined
 where
  name = tagValue "name" body
  memo = tagValue "memo" body
  joined
    | name `Text.isInfixOf` memo = memo
    | memo `Text.isInfixOf` name = name
    | otherwise = name <> " " <> memo

-- | Writes the amount with @.@, since some banks use the comma. The format has no
-- thousands, but some banks write them: with both separators, the last one is of the
-- cents.
amountIn :: Text -> Either TableError Text
amountIn text
  | isJust (Decimal.parse amount) = Right amount
  | otherwise = Left (Unreadable "a transaction without an amount")
 where
  joined = Text.concat (Text.words text) -- "- 10.00"
  amount = case map fst (sortOn (negate . snd) (positions joined)) of
    [_, thousands] -> Text.replace "," "." (Text.replace thousands "" joined)
    _ -> replaceFirst "," "." joined
  positions content =
    [ (mark, position)
    | mark <- [".", ","]
    , let position = Text.length (fst (Text.breakOnEnd mark content))
    , position > 0
    ]

replaceFirst :: Text -> Text -> Text -> Text
replaceFirst old new text = case Text.breakOn old text of
  (_, "") -> text
  (before, found) -> before <> new <> Text.drop (Text.length old) found

-- | What comes after a tag, up to the next one or the end of the line.
tagValue
  :: Text
  -- ^ the name of the tag, in lower case
  -> Text
  -> Text
tagValue tag body = fromMaybe unquoted (literalIn value)
 where
  mark = "<" <> tag <> ">"
  (before, found) = Text.breakOn mark (lowerTags body)
  value = if Text.null found then "" else Text.drop (Text.length before + Text.length mark) body
  unquoted = Text.strip (Entity.decodeHtml (Text.takeWhile (`notElem` ['<', '\r', '\n']) value))
  literalIn = fmap (Text.strip . fst . Text.breakOn "]]>") . Text.stripPrefix "<![CDATA[" . Text.strip
