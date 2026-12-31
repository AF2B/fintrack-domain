-- | Talks to PostgreSQL: queries written by hand, transactions and one turn for each
-- owner. A database that fails is an exception, which becomes the answer 500.
module FinTrack.Service.Database
  ( -- * Connections
    Database
  , withDatabase
  , address
  , DatabaseFailure (..)
  , answers

    -- * Running
  , Query
  , run
  , Write
  , write
  , writeFor
  , Keeping (..)
  , writeOrTry
  , refuse
  , query

    -- * Statements
  , rows
  , firstRow
  , theRow
  , execute
  , script
  , whenUnique

    -- * Values
  , Parameters
  , value
  , optional
  , many
  , columns
  , Column (..)
  , Row
  , column
  , optionalColumn
  , parsedColumn
  , manyColumn
  )
where

import Control.Exception (Exception (..), bracket, throwIO)
import Control.Monad.Except (ExceptT, catchError, runExceptT, throwError, withExceptT)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Data.ByteString (ByteString)
import Data.Either (isRight)
import Data.Functor.Contravariant ((>$<))
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction)
import FinTrack.Direction qualified as Direction
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Http.Combinators (Owner (..))
import FinTrack.Service.Turns (Turns)
import FinTrack.Service.Turns qualified as Turns
import Hasql.Connection.Settings qualified as Connection
import Hasql.Decoders qualified as Decoders
import Hasql.Encoders qualified as Encoders
import Hasql.Errors qualified as Errors
import Hasql.Pool (Pool)
import Hasql.Pool qualified as Pool
import Hasql.Pool.Config qualified as Pool
import Hasql.Session (Session)
import Hasql.Session qualified as Session
import Hasql.Statement qualified as Statement
import Pqi.Ffi qualified

-- | An open database.
data Database = Database
  { pool :: Pool
  , turns :: Turns Owner
  }

-- | The database did not do what was asked. The text never has a value of a person.
newtype DatabaseFailure = DatabaseFailure Text
  deriving stock (Show)

instance Exception DatabaseFailure where
  displayException (DatabaseFailure cause) = Text.unpack cause

-- | Reads the address of a database. A wrong one is never repeated: it has a password.
address :: Text -> Either Text Text
address text
  | any (`Text.isPrefixOf` text) ["postgres://", "postgresql://"] = Right text
  | otherwise = Left "an address such as postgres://user:password@host:5432/name"

-- | Opens a database for the duration of an action. It connects on the first use: the
-- service starts, and tells that it is not ready, while the database is down.
withDatabase :: Text -> (Database -> IO a) -> IO a
withDatabase url action = bracket (Pool.acquire Pqi.Ffi.adapter settings) Pool.release $ \pool -> do
  turns <- Turns.new
  action Database{pool, turns}
 where
  settings =
    Pool.settings
      [ Pool.size maximumConnections
      , Pool.acquisitionTimeout 10
      , Pool.agingTimeout (30 * 60)
      , Pool.idlenessTimeout (5 * 60)
      , Pool.staticConnectionSettings (Connection.connectionString url)
      ]

-- | The sum over every instance must stay below the limit of the database.
maximumConnections :: Int
maximumConnections = 10

-- | Tells whether the database answers.
answers :: Database -> IO Bool
answers database = isRight <$> transaction database reading (Session.script "SELECT 1")

-- | Reads or writes, always in a transaction.
type Query = Session

-- | A change that can still be refused: then nothing of it stays.
type Write refusal = ExceptT refusal Session

-- | Reads from one version of the data, even with many statements.
run :: Database -> Query a -> IO a
run database action = transaction database reading (orAbandon action <* Session.script "COMMIT") >>= orThrow

reading :: Text
reading = "BEGIN ISOLATION LEVEL REPEATABLE READ READ ONLY"

-- | Changes the data.
write :: Database -> Write refusal a -> IO (Either refusal a)
write database action = transaction database "BEGIN" change >>= orThrow
 where
  change = do
    result <- orAbandon (runExceptT action)
    Session.script (either (const "ROLLBACK") (const "COMMIT") result)
    pure result

-- | Changes the data of an owner, one change at a time. The rules that read before
-- writing need no other lock.
--
-- The changes also wait for each other before they take a connection. The database
-- alone would keep them apart, but there each one waits with a connection in hand: a
-- few of one person, behind a slow one, would leave none for everybody else.
writeFor :: Database -> Owner -> Write refusal a -> IO (Either refusal a)
writeFor database owner action =
  Turns.taking database.turns owner . write database $ query lockOwner >> action
 where
  lockOwner :: Query Bool
  lockOwner = theRow "SELECT pg_advisory_xact_lock(hashtextextended($1::text, 0)) IS NULL" (value owner) column

-- | Whether a change stays.
data Keeping
  = Keep
  | -- | everything is checked, and then undone
    OnlyTry
  deriving stock (Eq, Show)

-- | Changes the data of an owner, or only finds out whether the change is possible.
writeOrTry :: Keeping -> Database -> Owner -> Write refusal () -> IO (Either refusal ())
writeOrTry Keep database owner action = writeFor database owner action
writeOrTry OnlyTry database owner action =
  either (maybe (Right ()) Left) Right
    <$> writeFor database owner (withExceptT Just action >> refuse Nothing)

-- | Gives up a change, with the reason.
refuse :: refusal -> Write refusal a
refuse = throwError

-- | Runs a statement as a part of a change.
query :: Query a -> Write refusal a
query = lift

orAbandon :: Session a -> Session a
orAbandon action = action `catchError` \failed -> Session.script "ROLLBACK" >> throwError failed

-- | Runs a transaction. When the database restarts, the connections that wait in the pool
-- are dead, and each one tells it only when it is used. A transaction that could not even
-- begin did nothing, so it is safe to try the next connection.
transaction
  :: Database
  -> Text
  -- ^ the statement that begins it
  -> Session a
  -- ^ everything else, until its end
  -> IO (Either Pool.UsageError a)
transaction database begin action = attempt maximumConnections
 where
  attempt remaining = do
    hasBegun <- newIORef False
    result <-
      Pool.use database.pool (Session.script begin >> liftIO (writeIORef hasBegun True) >> action)
    isUntouched <- not <$> readIORef hasBegun
    case result of
      Left (Pool.SessionUsageError _) | isUntouched && remaining > 0 -> attempt (remaining - 1)
      _ -> pure result

orThrow :: Either Pool.UsageError a -> IO a
orThrow = either (throwIO . DatabaseFailure . describe) pure

describe :: Pool.UsageError -> Text
describe = \case
  Pool.SessionUsageError
    (Errors.SessionUseError (Errors.StatementSessionError _ _ statement _ _ cause)) -> Text.show cause <> " in " <> Text.strip statement
  other -> Text.show other

-- | Runs a statement and gives every row.
rows :: Text -> Parameters -> Row a -> Query [a]
rows statement parameters row = perform statement parameters (Decoders.rowList row)

-- | Runs a statement and gives its only row, when there is one.
firstRow :: Text -> Parameters -> Row a -> Query (Maybe a)
firstRow statement parameters row = perform statement parameters (Decoders.rowMaybe row)

-- | Runs a statement that always gives one row.
theRow :: Text -> Parameters -> Row a -> Query a
theRow statement parameters row = perform statement parameters (Decoders.singleRow row)

-- | Runs a statement and tells how many rows it changed.
execute :: Text -> Parameters -> Query Int
execute statement parameters = fromIntegral <$> perform statement parameters Decoders.rowsAffected

-- | Runs commands that take no value and give nothing, such as the ones that change the
-- tables.
script :: Text -> Query ()
script = Session.script

perform :: Text -> Parameters -> Decoders.Result a -> Query a
perform statement (Parameters parameters) result = Session.statement () (Statement.preparable statement parameters result)

-- | Refuses a change that repeats what must be unique.
whenUnique
  :: Query a
  -> refusal
  -- ^ the reason to give when it is not
  -> Write refusal a
whenUnique action refusal = lift ((Right <$> action) `catchError` handle) >>= either refuse pure
 where
  handle failed =
    if Errors.toSqlState failed == Just uniqueViolation then pure (Left refusal) else throwError failed
  uniqueViolation = "23505"

-- | The values of a statement, in the order of @$1@, @$2@ and so on. They join with '<>'.
newtype Parameters = Parameters (Encoders.Params ())
  deriving newtype (Semigroup, Monoid)

-- | A value that is always there.
value :: (Column a) => a -> Parameters
value given = Parameters (const given >$< Encoders.param (Encoders.nonNullable encoder))

-- | A value that may be null.
optional :: (Column a) => Maybe a -> Parameters
optional given = Parameters (const given >$< Encoders.param (Encoders.nullable encoder))

-- | Many values as one parameter, for @= ANY ($1)@.
many :: (Column a) => [a] -> Parameters
many given =
  Parameters
    ( const given
        >$< Encoders.param (Encoders.nonNullable (Encoders.foldableArray (Encoders.nonNullable encoder)))
    )

-- | One field of many rows as one parameter, for @unnest@. It may have nulls.
columns :: (Column a) => (row -> Maybe a) -> [row] -> Parameters
columns field given =
  Parameters
    ( const (map field given)
        >$< Encoders.param (Encoders.nonNullable (Encoders.foldableArray (Encoders.nullable encoder)))
    )

-- | A row that a statement gives.
type Row = Decoders.Row

-- | The next column of a row.
column :: (Column a) => Row a
column = Decoders.column (Decoders.nonNullable decoder)

-- | The next column of a row, which may be null.
optionalColumn :: (Column a) => Row (Maybe a)
optionalColumn = Decoders.column (Decoders.nullable decoder)

-- | Reads a column that holds the code of something.
parsedColumn
  :: Text
  -- ^ what the code names, to report one that nothing has
  -> (Text -> Maybe a)
  -> Row a
parsedColumn name parse = Decoders.column (Decoders.nonNullable (parsed name parse))

-- | The next column of a row, which is an array.
manyColumn :: (Column a) => Row [a]
manyColumn = Decoders.column (Decoders.nonNullable (Decoders.listArray (Decoders.nonNullable decoder)))

-- | A type that a column can keep.
class Column a where
  encoder :: Encoders.Value a
  decoder :: Decoders.Value a

instance Column Bool where
  encoder = Encoders.bool
  decoder = Decoders.bool

instance Column Int where
  encoder = fromIntegral >$< Encoders.int8
  decoder = fromIntegral <$> Decoders.int8

instance Column Text where
  encoder = Encoders.text
  decoder = Decoders.text

instance Column ByteString where
  encoder = Encoders.bytea
  decoder = Decoders.bytea

instance Column UUID where
  encoder = Encoders.uuid
  decoder = Decoders.uuid

instance Column UTCTime where
  encoder = Encoders.timestamptz
  decoder = Decoders.timestamptz

instance Column Owner where
  encoder = (\(Owner owner) -> owner) >$< Encoders.uuid
  decoder = Owner <$> Decoders.uuid

-- | The amounts of a person are far below the limit of the column.
instance Column Cents where
  encoder = (fromInteger @Int64 . Money.toInteger) >$< Encoders.int8
  decoder = Money.cents . toInteger <$> Decoders.int8

instance Column Date where
  encoder = Calendar.toDay >$< Encoders.date
  decoder = Decoders.refine (maybe (Left "a day out of range") Right . Calendar.dateOf) Decoders.date

-- | A month is its first day.
instance Column Month where
  encoder = (`Calendar.dayIn` 1) >$< encoder
  decoder = Calendar.monthOf <$> decoder

instance Column Direction where
  encoder = Direction.code >$< Encoders.text
  decoder = parsed "an unknown direction" Direction.parse

instance Column Category where
  encoder = Category.code >$< Encoders.text
  decoder = parsed "an unknown category" Category.parse

parsed :: Text -> (Text -> Maybe a) -> Decoders.Value a
parsed expected parse = Decoders.refine (maybe (Left expected) Right . parse) Decoders.text
