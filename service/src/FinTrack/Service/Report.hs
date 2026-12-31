-- | Sends the errors to Sentry, when the environment tells where it is.
module FinTrack.Service.Report
  ( Destination
  , destination
  , Identity (..)
  , withReports
  )
where

import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
  ( atomically
  , check
  , newTBQueueIO
  , newTVarIO
  , readTBQueue
  , readTVar
  , writeTVar
  )
import Control.Concurrent.STM.TBQueue (isEmptyTBQueue, isFullTBQueue, writeTBQueue)
import Control.Exception (SomeException, try)
import Control.Monad (forever, unless, void, when)
import Data.Aeson (Value (..), (.=))
import Data.Aeson qualified as Json
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Log (Level (..), Logger)
import FinTrack.Service.Log qualified as Log
import Network.HTTP.Client qualified as Http
import Network.HTTP.Client.TLS (newTlsManager)
import System.Timeout (timeout)

-- | The address of a project of Sentry.
data Destination = Destination
  { endpoint :: Text
  , key :: Text
  }
  deriving stock (Eq)

-- | Reads an address such as @https://key\@host/1@.
destination :: Text -> Either Text Destination
destination value = case Text.splitOn "://" value of
  [scheme, rest]
    | (key, afterKey) <- Text.breakOn "@" rest
    , (host, project) <- Text.breakOnEnd "/" (Text.drop 1 afterKey)
    , not (any Text.null [key, host, project]) ->
        Right Destination{endpoint = scheme <> "://" <> host <> "api/" <> project <> "/envelope/", key}
  _ -> Left "an address of Sentry"

-- | What identifies this process in a report.
data Identity = Identity
  { environment :: Text
  -- ^ such as @production@
  , release :: Text
  }

-- | Gives an action a logger that also reports each error. Only the message, the error
-- and the identifier of the request leave the process: the other fields stay out,
-- because they may hold personal data.
withReports
  :: Identity
  -> Maybe Destination
  -- ^ nothing turns the reports off
  -> Logger
  -> (Logger -> IO a)
  -> IO a
withReports _ Nothing logger action = action logger
withReports identity (Just target) logger action = do
  manager <- newTlsManager
  queue <- newTBQueueIO queueLength
  sending <- newTVarIO False
  let enqueue level message fields = when (level == Error) . atomically $ do
        isFull <- isFullTBQueue queue
        unless isFull (writeTBQueue queue (message, fields))
      next = atomically (readTBQueue queue <* writeTVar sending True)
      sendNext = next >>= send manager identity target >> atomically (writeTVar sending False)
      flush = atomically $ do
        isEmpty <- isEmptyTBQueue queue
        isSending <- readTVar sending
        check (isEmpty && not isSending)
  withAsync (forever sendNext) $ \_ -> action (Log.custom enqueue `Log.alsoTo` logger) <* timeout flushMicroseconds flush
 where
  queueLength = 100
  flushMicroseconds = 2_000_000

-- | Sends one report. A failure to report is not worth another one.
send :: Http.Manager -> Identity -> Destination -> (Text, [Pair]) -> IO ()
send manager identity target (message, fields) = do
  event <- Text.replace "-" "" . Uuid.toText <$> Identifier.new
  let request =
        (Http.parseRequest_ (Text.unpack target.endpoint))
          { Http.method = "POST"
          , Http.requestHeaders = headers
          , Http.requestBody = Http.RequestBodyLBS (envelope event)
          }
  void (try @SomeException (Http.httpNoBody request manager))
 where
  headers =
    [ ("Content-Type", "application/x-sentry-envelope")
    ,
      ( "X-Sentry-Auth"
      , "Sentry sentry_version=7, sentry_client=fintrack/1.0, sentry_key=" <> encodeUtf8 target.key
      )
    ]
  envelope event =
    LazyBytes.intercalate
      "\n"
      [ Json.encode (Json.object ["event_id" .= event])
      , Json.encode (Json.object ["type" .= ("event" :: Text)])
      , Json.encode . Json.object $
          [ "event_id" .= event
          , "level" .= ("error" :: Text)
          , "platform" .= ("haskell" :: Text)
          , "environment" .= identity.environment
          , "release" .= identity.release
          , "message" .= Text.intercalate ": " (message : [cause | ("error", String cause) <- fields])
          , "tags" .= Json.object [("request_id", value) | ("request_id", value) <- fields]
          ]
      ]
