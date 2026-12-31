-- | Turns an API into a program that answers requests, with what every service does for
-- each one: an identifier, a line in the log, the metrics and a readable refusal.
module FinTrack.Service.Http
  ( Service (..)
  , application

    -- * Parts of an application
  , surrounded
  , answering
  , refusing

    -- * Health
  , Health
  , HealthRoutes (..)
  , health
  )
where

import Control.Exception
  ( SomeAsyncException
  , SomeException
  , displayException
  , fromException
  , throwIO
  , try
  )
import Control.Monad.Except (throwError)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson ((.=))
import Data.ByteString qualified as Bytes
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Typeable (typeRep)
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Http.Action (Action, Context (..))
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators (failureResponse, requestIdHeader, requestIdOf)
import FinTrack.Service.Http.Routes (Routes (..), patternOf)
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Log (Logger)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Metrics (Metrics)
import FinTrack.Service.Metrics qualified as Metrics
import FinTrack.Service.Problem (Problem)
import FinTrack.Service.Problem qualified as Problem
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Network.HTTP.Types (Method, hAccept, statusCode)
import Network.Wai (Middleware, Request (..), mapResponseHeaders, responseStatus)
import Servant.API
import Servant.Server hiding (respond, route)
import Servant.Server.Generic (AsServerT)
import Servant.Server.Internal (responseServerError)
import System.Timeout (timeout)

-- | What a service needs to answer.
data Service = Service
  { logger :: Logger
  , metrics :: Metrics
  , timeLimit :: Int
  -- ^ the longest time of an action, in seconds
  }

-- | Builds the program that answers the requests of an API.
application
  :: forall api
   . (HasServer api '[ErrorFormatters], Routes api)
  => Service
  -> Proxy api
  -> ServerT api Action
  -- ^ one action for each route
  -> Application
application service api actions = surrounded service (patternOf (routes api)) (answering service api actions)

-- | Does what every service does around whatever answers the requests: it gives each one an
-- identifier, and records it in the log and in the metrics.
surrounded
  :: Service
  -> (Method -> [Text] -> Maybe Text)
  -- ^ the name of the route of a request, which never has a value that somebody typed
  -> Middleware
surrounded service patternFor = identify . withoutEmptyValues . observe service patternFor

-- | Answers the requests of an API, and nothing else.
answering
  :: forall api
   . (HasServer api '[ErrorFormatters])
  => Service
  -> Proxy api
  -> ServerT api Action
  -> Application
answering service api actions request =
  serveWithContext
    api
    (formatters :. EmptyContext)
    (hoistServerWithContext api formatting (answer service request) actions)
    request
 where
  formatting = Proxy @'[ErrorFormatters]

-- | Answers any request with a problem.
refusing :: Problem -> Application
refusing problem request respond = respond (responseServerError (refusal problem request))

-- | Runs the action of a request. Whatever fails, one request never takes the others down.
answer :: Service -> Request -> Action a -> Handler a
answer service request action = do
  result <- liftIO . try . timeout (service.timeLimit * microseconds) $ Action.run context action
  case result of
    Right (Just (Right value)) -> pure value
    Right (Just (Left failed)) -> refuse failed
    Right Nothing -> do
      liftIO (Log.warning context.logger "request took too long" [])
      refuse (Problem.failure Problem.unavailable)
    Left exception
      | isAsynchronous exception -> liftIO (throwIO exception)
      | otherwise -> do
          liftIO (Log.failure context.logger "request failed" ["error" .= displayException exception])
          refuse (Problem.failure Problem.internalError)
 where
  requestId = requestIdOf request
  context = Context{requestId, logger = Log.withFields ["request_id" .= requestId] service.logger}
  refuse = throwError . failureResponse requestId
  microseconds = 1_000_000

isAsynchronous :: SomeException -> Bool
isAsynchronous exception = isJust (fromException @SomeAsyncException exception)

-- | Refusals of Servant itself, in the form of all the others.
formatters :: ErrorFormatters
formatters =
  defaultErrorFormatters
    { bodyParserErrorFormatter = \_ request _ -> badRequest request
    , urlParseErrorFormatter = \combinator request _ ->
        -- An identifier that is not valid names nothing.
        if combinator == typeRep (Proxy @Capture') then notFound request else badRequest request
    , headerParseErrorFormatter = \_ request _ -> badRequest request
    , notFoundErrorFormatter = notFound
    }
 where
  badRequest = refusal Problem.badRequest
  notFound = refusal Problem.notFound

refusal :: Problem -> Request -> ServerError
refusal problem request = failureResponse (requestIdOf request) (Problem.failure problem)

-- | Gives every request an identifier, kept when the caller sends a valid one.
identify :: Middleware
identify next request respond = do
  identifier <-
    maybe Identifier.new pure (lookup requestIdHeader (requestHeaders request) >>= Uuid.fromASCIIBytes)
  let header = (requestIdHeader, Uuid.toASCIIBytes identifier)
      -- Each route answers in one format, whatever the caller prefers.
      others = filter ((`notElem` [requestIdHeader, hAccept]) . fst) (requestHeaders request)
  next request{requestHeaders = header : others} (respond . mapResponseHeaders (header :))

-- | Takes out the parameters and the headers without a value: a form sends them for what the
-- person left blank, and they mean the same as absent ones.
withoutEmptyValues :: Middleware
withoutEmptyValues next request =
  next
    request
      { queryString = filter (maybe True (not . Bytes.null) . snd) (queryString request)
      , requestHeaders = filter (not . Bytes.null . snd) (requestHeaders request)
      }

-- | Records and logs every request.
observe :: Service -> (Method -> [Text] -> Maybe Text) -> Middleware
observe service patternFor next request respond = do
  start <- getMonotonicTime
  next request $ \response -> do
    received <- respond response
    end <- getMonotonicTime
    let route = fromMaybe "unmatched" (patternFor (requestMethod request) (pathInfo request))
        status = statusCode (responseStatus response)
    Metrics.observeRequest service.metrics route status (end - start)
    Log.info
      service.logger
      "request finished"
      [ "request_id" .= requestIdOf request
      , "route" .= route
      , "status" .= status
      , "duration_ms" .= (round ((end - start) * 1000) :: Int)
      ]
    pure received

-- | Whether the service lives and whether it can work.
type Health = NamedRoutes HealthRoutes

-- | The routes that an orchestrator asks.
data HealthRoutes mode = HealthRoutes
  { alive :: mode :- "healthz" :> NoContentVerb 'GET
  , ready :: mode :- "readyz" :> NoContentVerb 'GET
  }
  deriving stock (Generic)

-- | Answers the health of a service. The first route ignores the dependencies:
-- restarting the program does not repair a database that is down.
health
  :: Maybe (IO Bool)
  -- ^ tells whether the dependencies answer, when there is any
  -> HealthRoutes (AsServerT Action)
health dependencies = HealthRoutes{alive = pure NoContent, ready}
 where
  ready =
    liftIO (fromMaybe (pure True) dependencies) >>= \case
      True -> pure NoContent
      False -> do
        Action.logged (\logger -> Log.warning logger "a dependency does not answer" [])
        Action.refuse Problem.unavailable
