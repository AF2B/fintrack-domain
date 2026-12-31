-- | Checks what every service does in the same way.
module Main (main) where

import Data.Maybe (maybeToList)
import Data.Text qualified as Text
import FinTrack.Service.ClientTest qualified
import FinTrack.Service.DatabaseTest qualified
import FinTrack.Service.HttpTest qualified
import FinTrack.Service.OperationTest qualified
import FinTrack.Service.SettingsTest qualified
import System.Environment (lookupEnv)
import Test.Tasty (defaultMain, testGroup)

-- | The tests of the database run when the environment names one.
main :: IO ()
main = do
  database <- lookupEnv "TEST_DATABASE_URL"
  defaultMain $
    testGroup
      "fintrack-service"
      ( [ FinTrack.Service.SettingsTest.tests
        , FinTrack.Service.OperationTest.tests
        , FinTrack.Service.ClientTest.tests
        , FinTrack.Service.HttpTest.tests
        ]
          <> (FinTrack.Service.DatabaseTest.tests . Text.pack <$> maybeToList database)
      )
