-- | The command line of a service: it serves, prepares its database and tells its version.
module FinTrack.Service.Program
  ( Program (..)
  , Command (..)
  , serve
  , migrate
  , run
  , runOne
  )
where

import Control.Exception (Exception (..), Handler (..), IOException, catches)
import Control.Monad (join)
import Data.Foldable (fold)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import FinTrack.Service.Database (Database)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Migration (Migration, Refusal (..))
import FinTrack.Service.Migration qualified as Migration
import FinTrack.Service.Settings qualified as Settings
import Options.Applicative
import System.Exit (die)

-- | A service that a command line can start.
data Program = Program
  { name :: Text
  , summary :: Text
  , commands :: [Command]
  }

-- | Something that a service does.
data Command = Command
  { name :: Text
  , summary :: Text
  , action :: IO ()
  }

-- | The command that answers requests.
serve :: IO () -> Command
serve = Command "serve" "Answer the requests"

-- | The command that prepares the database that @DATABASE_URL@ names.
migrate :: [Migration] -> Command
migrate migrations = Command "migrate" "Bring the tables to the version of this program" $ do
  url <- Settings.load (Settings.required "DATABASE_URL" Database.address)
  Database.withDatabase url apply
 where
  apply :: Database -> IO ()
  apply database = Migration.migrate database migrations >>= either stop pure
  stop (Unfinished version) = die ("the version " <> show version <> " of the tables is not finished: repair it and try again")

-- | Runs a program that has many services: the first word chooses one.
run
  :: Text
  -- ^ the version
  -> [Program]
  -> IO ()
run version programs = start version "FinTrack, a personal finance application" (foldMap programCommand programs)
 where
  programCommand program = subcommand program.name program.summary (commandsOf program.commands)

-- | Runs a program that has only one service.
runOne
  :: Text
  -- ^ the version
  -> Program
  -> IO ()
runOne version program = start version program.summary (foldMap single program.commands)
 where
  single one = subcommand one.name one.summary (pure one.action)

start :: Text -> Text -> Mod CommandFields (IO ()) -> IO ()
start version summary choices =
  join (customExecParser (prefs showHelpOnEmpty) (info parser (progDesc (Text.unpack summary))))
    `catches` explained
 where
  -- What whoever starts the program can solve is told in plain words, without a trace.
  explained =
    [ Handler (\problems -> die (displayException (problems :: Settings.Problems)))
    , Handler (\failure -> die (displayException (failure :: Database.DatabaseFailure)))
    , Handler (\failure -> die (displayException (failure :: IOException)))
    ]
  parser = hsubparser (choices <> versionCommand) <**> helper
  versionCommand = subcommand "version" "Print the version of the program" (pure (Text.putStrLn version))

commandsOf :: [Command] -> Parser (IO ())
commandsOf commands = hsubparser (fold [subcommand one.name one.summary (pure one.action) | one <- commands])

subcommand :: Text -> Text -> Parser a -> Mod CommandFields a
subcommand name summary parser = command (Text.unpack name) (info parser (progDesc (Text.unpack summary)))
