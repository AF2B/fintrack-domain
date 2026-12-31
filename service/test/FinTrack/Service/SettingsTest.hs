module FinTrack.Service.SettingsTest (tests) where

import Data.Aeson (Value, decode)
import Data.Aeson.Types (parseMaybe)
import Data.Bifunctor (second)
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import FinTrack.Service (Common (..), commonSettings)
import FinTrack.Service.Fields qualified as Fields
import FinTrack.Service.Log (Level (..))
import FinTrack.Service.Settings (Address (..), Problems (..))
import FinTrack.Service.Settings qualified as Settings
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "settings and bodies"
    [ testCase "the defaults are enough" $
        common [] @?= Right (Address "" 8081, Address "127.0.0.1" 9091, Info, "development")
    , testCase "the environment wins" $
        common [("LISTEN_ADDRESS", "127.0.0.1:9000"), ("LOG_LEVEL", "warning"), ("ENVIRONMENT", "")]
          @?= Right (Address "127.0.0.1" 9000, Address "127.0.0.1" 9091, Warning, "development")
    , testCase "every wrong setting is told, and never its value" $
        common
          [ ("LISTEN_ADDRESS", "localhost")
          , ("LOG_LEVEL", "loud")
          , ("TIME_ZONE", "Mars/Base")
          , ("SENTRY_DSN", "s3cret")
          ]
          @?= Left
            ( Problems
                ( "LISTEN_ADDRESS must be an address such as 127.0.0.1:8080"
                    :| [ "LOG_LEVEL must be one of debug, info, warning and error"
                       , "SENTRY_DSN must be an address of Sentry"
                       , "TIME_ZONE must be a time zone such as America/Sao_Paulo"
                       ]
                )
            )
    , testCase "an address needs a port that exists" $
        for_ ["", ":", "a:b", ":65536", ":80x"] $
          \address -> Settings.address address @?= Left "an address such as 127.0.0.1:8080"
    , testCase "another service has a scheme and a host" $ do
        Settings.url "http://ledger:8081/" @?= Right "http://ledger:8081"
        for_ ["", "ledger:8081", "http://", "http:///x"] $ \address -> Settings.url address @?= Left "an address such as http://ledger:8081"
    , testCase "a required setting must have a value" $
        second
          (const ())
          (Settings.readFrom [("DATABASE_URL", "")] (Settings.required "DATABASE_URL" Settings.text))
          @?= Left (Problems (pure "DATABASE_URL is not set"))
    , testCase "a body has only the fields that it knows" $ do
        pair "{\"a\":1,\"b\":2}" @?= Just (1, Just 2)
        pair "{\"a\":1,\"b\":null}" @?= Just (1, Nothing)
        pair "{}" @?= Just (0, Nothing)
        for_ ["{\"a\":1,\"c\":2}", "[]", "{\"a\":\"1\"}"] $ \body -> pair body @?= Nothing
    ]
 where
  common variables =
    (\settings -> (settings.listen, settings.admin, settings.level, settings.environment))
      <$> Settings.readFrom variables (commonSettings ":8081" "127.0.0.1:9091")

pair :: ByteString -> Maybe (Int, Maybe Int)
pair body =
  (decode body :: Maybe Value)
    >>= parseMaybe (Fields.record "Pair" ((,) <$> Fields.withDefault "a" 0 <*> Fields.optional "b"))
