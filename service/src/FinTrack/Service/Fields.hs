-- | Reads a JSON object and refuses the names that it does not know: a wrong name is a
-- mistake of who sends it, which silence would hide.
module FinTrack.Service.Fields
  ( Fields
  , required
  , optional
  , withDefault
  , record
  )
where

import Data.Aeson (FromJSON, Key, Object, Value, withObject, (.!=), (.:), (.:?))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.List ((\\))

-- | How to read some fields. They combine with '<*>', which also joins their names.
data Fields a = Fields
  { names :: [Key]
  , reader :: Object -> Parser a
  }
  deriving stock (Functor)

instance Applicative Fields where
  pure value = Fields{names = [], reader = const (pure value)}
  left <*> right =
    Fields
      { names = left.names <> right.names
      , reader = \object -> left.reader object <*> right.reader object
      }

-- | A field that must be there.
required :: (FromJSON a) => Key -> Fields a
required name = Fields{names = [name], reader = (.: name)}

-- | A field that may be absent or null.
optional :: (FromJSON a) => Key -> Fields (Maybe a)
optional name = Fields{names = [name], reader = (.:? name)}

-- | A field with the value to take when it is absent or null.
withDefault :: (FromJSON a) => Key -> a -> Fields a
withDefault name fallback = Fields{names = [name], reader = \object -> object .:? name .!= fallback}

-- | Reads an object that has only these fields.
record
  :: String
  -- ^ what the object is, for the message of an error
  -> Fields a
  -> Value
  -> Parser a
record name fields = withObject name $ \object -> case KeyMap.keys object \\ fields.names of
  [] -> fields.reader object
  unknown -> fail ("unknown fields: " <> show unknown)
