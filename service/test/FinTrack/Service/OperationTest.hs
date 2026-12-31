module FinTrack.Service.OperationTest (tests) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (atomically, check, newTVarIO, readTVar, writeTVar)
import Control.Monad (replicateM, when)
import Data.Aeson ((.=))
import Data.Aeson qualified as Json
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as Bytes
import Data.ByteString.Lazy.Char8 qualified as LazyBytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Log (Level (..))
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Report (Identity (..))
import FinTrack.Service.Report qualified as Report
import FinTrack.Service.Server qualified as Server
import FinTrack.Service.Settings (Address (..))
import Network.HTTP.Client qualified as Http
import Network.HTTP.Types (status200, status413)
import Network.Wai (Application, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)
import System.IO (SeekMode (AbsoluteSeek), hSeek)
import System.IO.Temp (withSystemTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "operation"
    [ testCase "a line of the log is one object, without the levels below the least" writesLines
    , testCase "a report has the error and the request, and no other field" reportsErrors
    , testCase "an identifier has the moment, the version and the variant" $ do
        Identifier.at 0x0123456789AB (Bytes.replicate 10 '\xFF')
          @?= Uuid.fromWords64 0x0123456789AB7FFF 0xBFFFFFFFFFFFFFFF
        first' <- Identifier.new
        second' <- Identifier.new
        assertBool "two are never the same" (first' /= second')
    , testCase "a server finishes the requests in progress before it ends" endsCleanly
    , testCase "a file that is refused before it arrives still gets its answer" refusesLargeBodies
    ]

writesLines :: IO ()
writesLines = withSystemTempFile "log" $ \_ handle -> do
  logger <- Log.toHandle Info handle
  Log.debug logger "hidden" []
  Log.info
    (Log.withFields ["request_id" .= ("request-1" :: Text)] logger)
    "order created"
    ["count" .= (2 :: Int)]
  hSeek handle AbsoluteSeek 0
  written <- Bytes.hGetContents handle
  map fields (Bytes.lines written) @?= [[Just "info", Just "order created", Just "request-1"]]
 where
  fields line = [Json.decodeStrict line >>= textAt name | name <- ["level", "msg", "request_id"]]

textAt :: Json.Key -> Json.Value -> Maybe Text
textAt name = parseMaybe (Json.withObject "line" (Json..: name))

reportsErrors :: IO ()
reportsErrors = do
  received <- newEmptyMVar
  let sentry request respond = strictRequestBody request >>= putMVar received >> respond (responseLBS status200 [] "")
  testWithApplication (pure sentry) $ \port -> do
    let target = Report.destination ("http://key@127.0.0.1:" <> Text.show port <> "/1")
    destination <- either (fail . Text.unpack) pure target
    Report.withReports Identity{environment = "test", release = "v1"} (Just destination) Log.silent $ \logger -> do
      Log.warning logger "not worth a report" []
      Log.failure
        logger
        "charge failed"
        [ "error" .= ("payment refused" :: Text)
        , "request_id" .= ("request-1" :: Text)
        , "email" .= ("ada@example.com" :: Text)
        ]
    report <- LazyBytes.unpack <$> takeMVar received
    let contains text = Text.isInfixOf text (Text.pack report)
    assertBool "the message and the error" (contains "charge failed: payment refused")
    assertBool "the request" (contains "request-1")
    assertBool "no personal data" (not (contains "ada@example.com"))

endsCleanly :: IO ()
endsCleanly = do
  started <- newEmptyMVar
  mayAnswer <- newEmptyMVar
  let slow _ respond = putMVar started () >> takeMVar mayAnswer >> respond (responseLBS status200 [] "done")
  withServer 18099 slow $ \address stop -> do
    manager <- Http.newManager Http.defaultManagerSettings
    withAsync (Http.httpLbs (Http.parseRequest_ address) manager) $ \request -> do
      takeMVar started
      stop
      putMVar mayAnswer ()
      response <- wait request
      Http.responseBody response @?= "done"

refusesLargeBodies :: IO ()
refusesLargeBodies = withServer 18098 refusing $ \address _ -> do
  manager <- Http.newManager Http.defaultManagerSettings
  let upload =
        (Http.parseRequest_ address)
          { Http.method = "POST"
          , Http.requestBody = Http.RequestBodyLBS (LazyBytes.replicate fiveMegabytes 'x')
          }
  -- A connection that breaks does not break every time.
  answers <- replicateM 10 (Http.responseStatus <$> Http.httpLbs upload manager)
  answers @?= replicate 10 status413
 where
  refusing _ respond = respond (responseLBS status413 [] "")
  fiveMegabytes = 5 * 1024 * 1024

-- | Runs a scenario with the address of a server and what asks it to stop. It ends after
-- the server does.
withServer :: Int -> Application -> (String -> IO () -> IO ()) -> IO ()
withServer port application scenario = do
  isStopped <- newTVarIO False
  listening <- newEmptyMVar
  let logger = Log.custom (\_ message _ -> when (message == "listening") (putMVar listening ()))
      stop = atomically (writeTVar isStopped True)
      serving = Server.serveUntil (readTVar isStopped >>= check) logger [(Address "127.0.0.1" port, application)]
  withAsync serving $ \server -> do
    takeMVar listening
    scenario ("http://127.0.0.1:" <> show port) stop
    stop
    wait server
