-- | What answers a request: an effect that may refuse it with a problem.
module FinTrack.Service.Http.Action
  ( Action
  , Context (..)
  , run
  , refuse
  , refuseWith
  , orRefuse
  , orElse
  , logged
  , concurrently
  , forConcurrently
  )
where

import Control.Concurrent.Async qualified as Async
import Control.Monad.Except (ExceptT, liftEither, runExceptT, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ReaderT, ask, asks, runReaderT)
import Data.Text (Text)
import FinTrack.Service.Log (Logger)
import FinTrack.Service.Problem (Failure, Problem)
import FinTrack.Service.Problem qualified as Problem

-- | An effect made for one request. What the caller did wrong is a value; an exception
-- is always a failure of the service.
type Action = ReaderT Context (ExceptT Failure IO)

-- | What an action knows about its request.
data Context = Context
  { requestId :: Text
  , logger :: Logger
  -- ^ every line carries the identifier of the request
  }

-- | Runs an action for a request.
run :: Context -> Action a -> IO (Either Failure a)
run context action = runExceptT (runReaderT action context)

-- | Stops with a problem.
refuse :: Problem -> Action a
refuse = refuseWith . Problem.failure

-- | Stops with a problem and its details.
refuseWith :: Failure -> Action a
refuseWith = throwError

-- | Takes the value of a result, or stops with the failure that explains its error.
orRefuse :: Either e a -> (e -> Failure) -> Action a
orRefuse result explain = either (refuseWith . explain) pure result

-- | Takes a value that must be there, or stops with a problem.
orElse :: Maybe a -> Problem -> Action a
orElse value problem = maybe (refuse problem) pure value

-- | Writes to the log of the request.
logged :: (Logger -> IO ()) -> Action ()
logged write = asks (.logger) >>= liftIO . write

-- | Runs two actions at the same time. When both are refused, the first one explains.
concurrently :: Action a -> Action b -> Action (a, b)
concurrently first second = do
  context <- ask
  (one, other) <- liftIO (Async.concurrently (run context first) (run context second))
  (,) <$> liftEither one <*> liftEither other

-- | Runs an action for each item, all at the same time. It is for the few items that
-- the program itself chooses.
forConcurrently :: (Traversable list) => list a -> (a -> Action b) -> Action (list b)
forConcurrently items action = do
  context <- ask
  liftIO (Async.forConcurrently items (run context . action)) >>= traverse liftEither
