module FinTrack.Service.DatabaseTest (tests) where

import Control.Concurrent.Async (forConcurrently_)
import Control.Exception (try)
import Control.Monad (void)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Calendar qualified as Calendar
import FinTrack.Money qualified as Money
import FinTrack.Service.Database (Database, DatabaseFailure (..))
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner (..))
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Migration (Refusal (..))
import FinTrack.Service.Migration qualified as Migration
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

-- | They run one after the other: all of them use the same tables.
tests :: Text -> TestTree
tests url =
  testGroup
    "database"
    [ testCase "steps, changes and turns" (Database.withDatabase url (wholeLife url))
    , testCase "a database that is down is told, without its password" $
        Database.withDatabase "postgres://user:s3cret@127.0.0.1:1/none" $ \database -> do
          isUp <- Database.answers database
          isUp @?= False
          result <- try (Database.run database (Database.execute "SELECT 1" mempty))
          case result of
            Left (DatabaseFailure cause) -> assertBool (Text.unpack cause) (not ("s3cret" `Text.isInfixOf` cause))
            Right _ -> fail "it answered"
    ]

wholeLife :: Text -> Database -> Assertion
wholeLife url database = do
  reset
  Migration.migrate database steps >>= (@?= Right ())
  Migration.migrate database steps >>= (@?= Right ())
  owner <- Owner <$> Identifier.new
  writesAndReads owner
  refusedLeavesNothing owner
  oneAtATime owner
  survivesARestart owner
  change "UPDATE schema_migrations SET dirty = true"
  Migration.migrate database steps >>= (@?= Left (Unfinished 2))
  reset
 where
  reset = change "DROP TABLE IF EXISTS sample_counters, schema_migrations"
  change :: Text -> IO ()
  change statement =
    Database.write database (Database.query (Database.script statement))
      >>= (@?= (Right () :: Either () ()))
  steps =
    Migration.fromFiles
      [ ("000002_add_day.up.sql", "ALTER TABLE sample_counters ADD COLUMN day date;")
      ,
        ( "000001_create.up.sql"
        , "CREATE TABLE sample_counters (owner_id uuid PRIMARY KEY, total bigint NOT NULL);"
        )
      , ("000001_create.down.sql", "DROP TABLE sample_counters;")
      ]
  insert owner =
    Database.execute
      "INSERT INTO sample_counters (owner_id, total, day) VALUES ($1, 0, $2)"
      (Database.value owner <> Database.optional (Calendar.parseDate "2026-04-15"))
  totalOf owner =
    Database.run database $
      Database.firstRow
        "SELECT total, day FROM sample_counters WHERE owner_id = ANY ($1)"
        (Database.many [owner])
        ((,) <$> Database.column <*> Database.optionalColumn)

  writesAndReads owner = do
    inserted <- Database.writeFor database owner (Database.query (insert owner))
    inserted @?= (Right 1 :: Either () Int)
    found <- totalOf owner
    found @?= Just (Money.zero, Calendar.parseDate "2026-04-15")
    repeated <-
      Database.writeFor database owner (Database.whenUnique (insert owner) ("duplicate" :: Text))
    repeated @?= Left "duplicate"

  refusedLeavesNothing owner = do
    refused <- Database.writeFor database owner $ do
      _ <-
        Database.query
          (Database.execute "UPDATE sample_counters SET total = 99 WHERE owner_id = $1" (Database.value owner))
      Database.refuse ("no" :: Text)
    refused @?= (Left "no" :: Either Text ())
    found <- totalOf owner
    fmap fst found @?= Just Money.zero

  -- Each change reads the total and then writes it: without turns, some would be lost.
  oneAtATime owner = do
    forConcurrently_ [1 .. 40 :: Int] $ \_ -> void . Database.writeFor database owner $ do
      total <-
        Database.query
          ( Database.theRow
              "SELECT total FROM sample_counters WHERE owner_id = $1"
              (Database.value owner)
              Database.column
          )
      written <-
        Database.query
          ( Database.execute
              "UPDATE sample_counters SET total = $2 WHERE owner_id = $1"
              (Database.value owner <> Database.value (total + 1 :: Int))
          )
      for_ (if written == 1 then Nothing else Just ()) Database.refuse
    found <- totalOf owner
    fmap fst found @?= Just (Money.cents 40)

  -- Whoever restarts the database cuts every connection, also the ones that wait.
  survivesARestart owner = do
    forConcurrently_ [1 .. 10 :: Int] $ \_ -> totalOf owner
    cutConnections
    isUp <- Database.answers database
    isUp @?= True
    forConcurrently_ [1 .. 10 :: Int] $ \_ -> totalOf owner
    cutConnections
    changed <-
      Database.writeFor
        database
        owner
        ( Database.query
            ( Database.execute
                "UPDATE sample_counters SET total = total WHERE owner_id = $1"
                (Database.value owner)
            )
        )
    changed @?= (Right 1 :: Either () Int)
  cutConnections = Database.withDatabase url $ \another -> do
    cut <-
      Database.run another $
        Database.rows
          "SELECT pg_terminate_backend(pid, 5000) FROM pg_stat_activity WHERE datname = current_database() AND pid <> pg_backend_pid() AND backend_type = 'client backend'"
          mempty
          Database.column
    assertBool "some connection was cut" (or cut)
