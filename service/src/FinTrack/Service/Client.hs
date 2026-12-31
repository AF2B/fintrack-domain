-- | Asks another service, on behalf of the same person and with the same identifier.
module FinTrack.Service.Client
  ( Client
  , new
  , get
  , send
  , Query
  )
where

import Control.Exception (try)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (asks)
import Data.Aeson (FromJSON, (.=))
import Data.Aeson qualified as Json
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Http.Action (Action, Context (..))
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators (Owner (..), ownerHeader, requestIdHeader)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Problem (Problem)
import Network.HTTP.Client (HttpException, Manager, Request (..), Response (..))
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (statusCode, statusIsSuccessful)

-- | Another service.
data Client = Client
  { manager :: Manager
  , base :: Text
  , onFailure :: Problem
  }

-- | Builds a client.
new
  :: Int
  -- ^ the longest wait, in seconds
  -> Text
  -- ^ the address, such as @http://ledger:8081@
  -> Problem
  -- ^ what to answer when it does not give a usable answer
  -> IO Client
new seconds base onFailure = do
  manager <-
    Http.newManager
      Http.defaultManagerSettings
        { Http.managerResponseTimeout = Http.responseTimeoutMicro (seconds * 1_000_000)
        }
  pure Client{manager, base, onFailure}

-- | The parameters of an address.
type Query = [(ByteString, Text)]

-- | Reads something in JSON.
get :: (FromJSON a) => Client -> Owner -> Text -> Query -> Action a
get client owner path query = do
  content <- send client owner path query id
  either (\cause -> unusable client path ("error" .= cause)) pure (Json.eitherDecode content)

-- | Sends a request and gives the whole body of its answer.
send
  :: Client
  -> Owner
  -> Text
  -- ^ the path, such as @\/orders@
  -> Query
  -> (Request -> Request)
  -- ^ what else the request has: a method or a body
  -> Action LazyBytes.ByteString
send client (Owner identifier) path query change = do
  requestId <- asks (.requestId)
  let request =
        change
          ( Http.setQueryString
              [(name, Just (encodeUtf8 text)) | (name, text) <- query]
              (Http.parseRequest_ (Text.unpack (client.base <> path)))
          )
      headers = [(ownerHeader, Uuid.toASCIIBytes identifier), (requestIdHeader, encodeUtf8 requestId)]
  result <-
    liftIO
      ( try
          ( Http.withResponse
              request{requestHeaders = headers <> requestHeaders request}
              client.manager
              limited
          )
      )
  case result of
    Left exception -> unusable client path ("error" .= Text.show (exception :: HttpException))
    Right (status, _) | not (statusIsSuccessful status) -> unusable client path ("status" .= statusCode status)
    Right (_, Nothing) -> unusable client path ("error" .= ("the answer is too large" :: Text))
    Right (_, Just content) -> pure content
 where
  limited response = do
    content <- Http.brReadSome (responseBody response) (maximumBytes + 1)
    pure
      ( responseStatus response
      , if LazyBytes.length content > fromIntegral maximumBytes then Nothing else Just content
      )
  maximumBytes = 64 * 1024 * 1024

unusable :: Client -> Text -> Pair -> Action a
unusable client path cause = do
  Action.logged
    (\logger -> Log.warning logger "another service did not answer" ["path" .= path, cause])
  Action.refuse client.onFailure
