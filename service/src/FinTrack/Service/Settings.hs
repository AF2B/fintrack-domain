-- | Settings that come from the environment. Every one is checked when the program
-- starts, and one run tells everything that is wrong.
module FinTrack.Service.Settings
  ( Settings
  , load
  , readFrom
  , Problems (..)

    -- * Settings
  , required
  , withDefault

    -- * Readers
  , Reader
  , text
  , address
  , Address (..)
  , url
  , timeZone
  , logLevel
  )
where

import Control.Exception (Exception (..), throwIO)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Read qualified as Read
import Data.Time.Zones (TZ)
import Data.Time.Zones.All (tzByName)
import FinTrack.Service.Log (Level)
import FinTrack.Service.Log qualified as Log
import System.Environment (getEnvironment)

-- | How to build a value from the environment. Two of them combine with '<*>', and
-- the failures of both are kept.
newtype Settings a = Settings (Map Text Text -> Either Problems a)
  deriving stock (Functor)

instance Applicative Settings where
  pure value = Settings (const (Right value))
  Settings function <*> Settings argument = Settings $ \environment ->
    case (function environment, argument environment) of
      (Left first', Left second') -> Left (first' <> second')
      (Left problems, _) -> Left problems
      (_, Left problems) -> Left problems
      (Right apply, Right value) -> Right (apply value)

-- | What is wrong with the settings. It never holds a value, which may be a secret.
newtype Problems = Problems (NonEmpty Text)
  deriving stock (Show, Eq)
  deriving newtype (Semigroup)

instance Exception Problems where
  displayException (Problems problems) = Text.unpack (Text.intercalate "\n" (NonEmpty.toList problems))

-- | Reads the settings of this process, or stops it with everything that is wrong.
load :: Settings a -> IO a
load settings = do
  environment <- getEnvironment
  either
    throwIO
    pure
    (readFrom [(Text.pack name, Text.pack value) | (name, value) <- environment] settings)

-- | Reads the settings from a list of variables.
readFrom :: [(Text, Text)] -> Settings a -> Either Problems a
readFrom variables (Settings settings) = settings (Map.fromList variables)

-- | Turns the text of a variable into a value, or tells what was expected.
type Reader a = Text -> Either Text a

-- | A variable that must have a value.
required
  :: Text
  -- ^ its name, such as @DATABASE_URL@
  -> Reader a
  -> Settings a
required name reader = Settings $ \environment -> case Map.lookup name environment of
  Just value | not (Text.null value) -> named name (reader value)
  _ -> problem (name <> " is not set")

-- | A variable that takes a value when nobody gives one.
withDefault
  :: Text
  -- ^ its name
  -> Text
  -- ^ the text used when it is absent or empty
  -> Reader a
  -> Settings a
withDefault name fallback reader = Settings $ \environment ->
  named name . reader $ case Map.lookup name environment of
    Just value | not (Text.null value) -> value
    _ -> fallback

named :: Text -> Either Text a -> Either Problems a
named name = either (\expected -> problem (name <> " must be " <> expected)) Right

problem :: Text -> Either Problems a
problem = Left . Problems . NonEmpty.singleton

-- | Any text.
text :: Reader Text
text = Right

-- | Where a server listens.
data Address = Address
  { host :: Text
  -- ^ empty for every address of the machine
  , port :: Int
  }
  deriving stock (Show, Eq)

-- | An address such as @:8081@ or @127.0.0.1:9091@.
address :: Reader Address
address value = case Read.decimal number of
  Right (port, "") | not (Text.null before), port <= maximumPort -> Right Address{host = Text.dropEnd 1 before, port}
  _ -> Left "an address such as 127.0.0.1:8080"
 where
  (before, number) = Text.breakOnEnd ":" value
  maximumPort = 65535 :: Int

-- | The address of another service, such as @http://ledger:8081@.
url :: Reader Text
url value
  | any hasHost ["http://", "https://"] = Right (Text.dropWhileEnd (== '/') value)
  | otherwise = Left "an address such as http://ledger:8081"
 where
  hasHost scheme = maybe False (not . Text.null . Text.takeWhile (/= '/')) (Text.stripPrefix scheme value)

-- | The time zone that decides which day it is, such as @America/Sao_Paulo@. The
-- program carries the zones: the machine does not need them.
timeZone :: Reader TZ
timeZone value = maybe (Left "a time zone such as America/Sao_Paulo") Right (tzByName (encodeUtf8 value))

-- | The least severe line that is logged.
logLevel :: Reader Level
logLevel = maybe (Left "one of debug, info, warning and error") Right . Log.parseLevel
