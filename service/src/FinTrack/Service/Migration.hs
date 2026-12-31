-- | Brings the tables of a database to the version that the program expects.
module FinTrack.Service.Migration
  ( Migration
  , fromFiles
  , migrate
  , Refusal (..)
  )
where

import Control.Monad (forM_, unless, void)
import Data.ByteString (ByteString)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Text.Read qualified as Read
import FinTrack.Service.Database (Database, Write)
import FinTrack.Service.Database qualified as Database

-- | A step that changes the tables. A published one never changes.
data Migration = Migration
  { version :: Int
  , script :: Text
  }

-- | Reads the steps from files such as @000001_create_orders.up.sql@. Other names are
-- ignored.
fromFiles :: [(FilePath, ByteString)] -> [Migration]
fromFiles files = sortOn (.version) (mapMaybe read' files)
 where
  read' (name, content) = do
    numbered <- Text.stripSuffix ".up.sql" (Text.pack name)
    case Read.decimal numbered of
      Right (version, _) -> Just Migration{version, script = decodeUtf8Lenient content}
      Left _ -> Nothing

-- | Why the tables were not changed.
newtype Refusal
  = -- | An older program stopped in the middle of this version, and a person must
    -- look at it.
    Unfinished Int
  deriving stock (Show, Eq)

-- | Applies the steps that are missing, all or none. Two programs never do it at the
-- same time, and doing it again changes nothing.
--
-- The version is where golang-migrate kept it: a database of the older program goes on
-- from where it was.
migrate :: Database -> [Migration] -> IO (Either Refusal ())
migrate database migrations = Database.write database $ do
  Database.query (Database.script "SELECT pg_advisory_xact_lock(7241987034)")
  Database.query
    ( Database.script
        "CREATE TABLE IF NOT EXISTS schema_migrations (version bigint NOT NULL PRIMARY KEY, dirty boolean NOT NULL)"
    )
  current <- currentVersion
  let pending = filter ((> current) . (.version)) migrations
  forM_ pending (Database.query . Database.script . (.script))
  unless (null pending) $ do
    Database.query (Database.script "TRUNCATE schema_migrations")
    void . Database.query $
      Database.execute
        "INSERT INTO schema_migrations (version, dirty) VALUES ($1, false)"
        (Database.value (maximum (map (.version) pending)))

currentVersion :: Write Refusal Int
currentVersion = do
  found <-
    Database.query
      ( Database.firstRow
          "SELECT version, dirty FROM schema_migrations LIMIT 1"
          mempty
          ((,) <$> Database.column <*> Database.column)
      )
  let (version, isUnfinished) = fromMaybe (0, False) found
  if isUnfinished then Database.refuse (Unfinished version) else pure version
