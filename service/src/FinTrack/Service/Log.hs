-- | A structured log: one JSON object in each line.
--
-- Personal data never goes into a field: log the identifier only.
module FinTrack.Service.Log
  ( Level (..)
  , parseLevel
  , Logger
  , toHandle
  , silent
  , custom
  , withFields
  , alsoTo
  , debug
  , info
  , warning
  , failure
  )
where

import Control.Concurrent.MVar (newMVar, withMVar)
import Control.Monad (when)
import Data.Aeson ((.=))
import Data.Aeson qualified as Json
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy.Char8 qualified as LazyBytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (getCurrentTime)
import System.IO (Handle, hFlush)

-- | How severe a line is.
data Level = Debug | Info | Warning | Error
  deriving stock (Show, Eq, Ord, Enum, Bounded)

levelName :: Level -> Text
levelName = \case
  Debug -> "debug"
  Info -> "info"
  Warning -> "warning"
  Error -> "error"

-- | Reads the name of a level.
parseLevel :: Text -> Maybe Level
parseLevel name = lookup (Text.toLower name) [(levelName level, level) | level <- [minBound .. maxBound]]

-- | Where the lines go.
newtype Logger = Logger (Level -> Text -> [Pair] -> IO ())

-- | Builds a logger that does something with each line.
custom :: (Level -> Text -> [Pair] -> IO ()) -> Logger
custom = Logger

-- | Writes to a handle. Lines from many threads never mix.
toHandle
  :: Level
  -- ^ the least severe level that is written
  -> Handle
  -> IO Logger
toHandle least handle = do
  turn <- newMVar ()
  pure . Logger $ \level message fields -> when (level >= least) $ do
    now <- getCurrentTime
    let line =
          Json.encode (Json.object (["time" .= now, "level" .= levelName level, "msg" .= message] <> fields))
    withMVar turn $ \() -> LazyBytes.hPutStrLn handle line >> hFlush handle

-- | Writes nothing.
silent :: Logger
silent = Logger (\_ _ _ -> pure ())

-- | Adds the same fields to every line.
withFields :: [Pair] -> Logger -> Logger
withFields common (Logger write) = Logger (\level message fields -> write level message (common <> fields))

-- | Sends every line to two places.
alsoTo :: Logger -> Logger -> Logger
alsoTo (Logger second') (Logger first') = Logger $ \level message fields ->
  first' level message fields >> second' level message fields

-- | Something that only helps who looks for a problem.
debug :: Logger -> Text -> [Pair] -> IO ()
debug = at Debug

-- | Something that happens every day.
info :: Logger -> Text -> [Pair] -> IO ()
info = at Info

-- | Something strange that the service survives.
warning :: Logger -> Text -> [Pair] -> IO ()
warning = at Warning

-- | Something that a person must look at.
failure :: Logger -> Text -> [Pair] -> IO ()
failure = at Error

at :: Level -> Logger -> Text -> [Pair] -> IO ()
at level (Logger write) = write level
