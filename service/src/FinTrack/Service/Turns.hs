-- | Makes who shares a key wait for each other.
module FinTrack.Service.Turns
  ( Turns
  , new
  , taking
  )
where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVar, writeTVar)
import Control.Exception (bracket)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

-- | The keys that somebody uses now.
newtype Turns key = Turns (TVar (Map key Turn))

data Turn = Turn
  { place :: MVar ()
  , people :: Int
  -- ^ who has the turn and who waits for it
  }

-- | Nobody has a turn yet.
new :: IO (Turns key)
new = Turns <$> newTVarIO Map.empty

-- | Runs an action when no other one runs with the same key.
taking :: (Ord key) => Turns key -> key -> IO a -> IO a
taking (Turns turns) key action = bracket join leave (\turn -> withMVar turn.place (const action))
 where
  join = do
    fresh <- newMVar ()
    atomically $ do
      current <- readTVar turns
      let turn =
            maybe
              Turn{place = fresh, people = 1}
              (\found -> found{people = found.people + 1})
              (Map.lookup key current)
      turn <$ writeTVar turns (Map.insert key turn current)
  -- The last one forgets the key: the map never grows with the number of people.
  leave _ =
    atomically
      ( modifyTVar'
          turns
          (Map.update (\turn -> if turn.people == 1 then Nothing else Just turn{people = turn.people - 1}) key)
      )
