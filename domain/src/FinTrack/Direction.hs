-- | Tells money that comes in from money that goes out.
module FinTrack.Direction
  ( Direction (..)
  , code
  , parse
  , label
  , parseLabel
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), withText)
import Data.List (find)
import Data.Text (Text)
import Web.HttpApiData (FromHttpApiData (..))

-- | The directions money can take.
data Direction
  = -- | Money that comes in.
    Income
  | -- | Money that goes out.
    Expense
  deriving stock (Bounded, Enum, Eq, Ord, Show)

-- | The code that databases and services exchange.
code :: Direction -> Text
code = \case
  Income -> "entrada"
  Expense -> "saida"

-- | Reads what 'code' writes.
parse :: Text -> Maybe Direction
parse text = find ((== text) . code) [minBound .. maxBound]

-- | The text a person reads.
label :: Direction -> Text
label = \case
  Income -> "Entrada"
  Expense -> "Saída"

-- | Reads what 'label' writes, as in a cell of a spreadsheet.
parseLabel :: Text -> Maybe Direction
parseLabel text = find ((== text) . label) [minBound .. maxBound]

instance FromJSON Direction where
  parseJSON = withText "Direction" $ maybe (fail "unknown direction") pure . parse

instance ToJSON Direction where
  toJSON = toJSON . code
  toEncoding = toEncoding . code

instance FromHttpApiData Direction where
  parseUrlPiece = maybe (Left "unknown direction") Right . parse
