-- | What an entry is about: one of the built-in categories, or one that a person
-- created.
module FinTrack.Category
  ( Category (..)
  , Builtin (..)
  , code
  , parse
  , customKey

    -- * What a person sees
  , Info (..)
  , builtins
  , infoOf
  )
where

import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey (..)
  , FromJSONKeyFunction (..)
  , ToJSON (..)
  , ToJSONKey (..)
  , object
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
  )
import Data.Aeson.Types (toJSONKeyText)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as UUID
import Web.HttpApiData (FromHttpApiData (..))

-- | Identifies a category.
data Category
  = -- | One that everybody has.
    Builtin Builtin
  | -- | One that a person created.
    Custom UUID
  deriving stock (Eq, Ord, Show)

-- | The built-in categories, in the order a person sees them: what one spends, then
-- what one receives, then the rest.
data Builtin
  = Housing
  | Bills
  | Groceries
  | Food
  | Transport
  | Health
  | Education
  | Children
  | Pets
  | Clothing
  | Beauty
  | Leisure
  | Subscription
  | Travel
  | Gifts
  | Taxes
  | Insurance
  | Debts
  | Investments
  | Salary
  | ExtraIncome
  | Other
  deriving stock (Bounded, Enum, Eq, Ord, Show)

customPrefix :: Text
customPrefix = "custom-"

-- | The identifier that databases and services exchange.
code :: Category -> Text
code = \case
  Builtin builtin -> (describe builtin).builtinCode
  Custom key -> customPrefix <> UUID.toText key

-- | Reads what 'code' writes.
parse :: Text -> Maybe Category
parse text = case Text.stripPrefix customPrefix text of
  Just key -> Custom <$> UUID.fromText key
  Nothing -> Builtin <$> find ((== text) . (.builtinCode) . describe) [minBound .. maxBound]

-- | The key of a category that a person created; nothing means that it is built in.
customKey :: Category -> Maybe UUID
customKey = \case
  Custom key -> Just key
  Builtin _ -> Nothing

-- | A category as a person sees it.
data Info = Info
  { category :: Category
  , label :: Text
  , icon :: Text
  , isIncome :: Bool
  -- ^ it only makes sense for money that comes in
  }
  deriving stock (Eq, Show)

-- | Every built-in category, in display order.
builtins :: [Info]
builtins = map infoOf [minBound .. maxBound]

-- | How a person sees a built-in category.
infoOf :: Builtin -> Info
infoOf builtin =
  Info
    { category = Builtin builtin
    , label = description.builtinLabel
    , icon = description.builtinIcon
    , isIncome = builtin `elem` [Salary, ExtraIncome]
    }
 where
  description = describe builtin

data Description = Description
  { builtinCode :: Text
  , builtinLabel :: Text
  , builtinIcon :: Text
  }

-- The single source of what each built-in category is called.
describe :: Builtin -> Description
describe = \case
  Housing -> Description "moradia" "Moradia" "🏠"
  Bills -> Description "contas" "Contas de casa" "💡"
  Groceries -> Description "mercado" "Mercado" "🛒"
  Food -> Description "alimentacao" "Alimentação" "🍽️"
  Transport -> Description "transporte" "Transporte" "🚗"
  Health -> Description "saude" "Saúde" "🏥"
  Education -> Description "educacao" "Educação" "📚"
  Children -> Description "filhos" "Filhos" "🧸"
  Pets -> Description "pets" "Pets" "🐾"
  Clothing -> Description "vestuario" "Vestuário" "👕"
  Beauty -> Description "beleza" "Beleza" "💇"
  Leisure -> Description "lazer" "Lazer" "🎮"
  Subscription -> Description "assinatura" "Assinatura" "📱"
  Travel -> Description "viagem" "Viagem" "✈️"
  Gifts -> Description "presentes" "Presentes" "🎁"
  Taxes -> Description "impostos" "Impostos" "🧾"
  Insurance -> Description "seguros" "Seguros" "🛡️"
  Debts -> Description "dividas" "Dívidas" "💳"
  Investments -> Description "investimentos" "Investimentos" "📈"
  Salary -> Description "salario" "Salário" "💰"
  ExtraIncome -> Description "renda-extra" "Renda extra" "💼"
  Other -> Description "outro" "Outro" "📦"

instance FromJSON Category where
  parseJSON = withText "Category" $ maybe (fail "unknown category") pure . parse

instance ToJSON Category where
  toJSON = toJSON . code
  toEncoding = toEncoding . code

instance ToJSONKey Category where
  toJSONKey = toJSONKeyText code

instance FromJSONKey Category where
  fromJSONKey = FromJSONKeyTextParser (maybe (fail "unknown category") pure . parse)

instance FromHttpApiData Category where
  parseUrlPiece = maybe (Left "unknown category") Right . parse

instance ToJSON Info where
  toJSON info =
    object $
      ["id" .= info.category, "label" .= info.label, "icon" .= info.icon]
        <> ["income" .= True | info.isIncome]

instance FromJSON Info where
  parseJSON = withObject "Info" $ \fields ->
    Info
      <$> fields .: "id"
      <*> fields .: "label"
      <*> fields .: "icon"
      <*> (fromMaybe False <$> fields .:? "income")
