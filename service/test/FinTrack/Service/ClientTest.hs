module FinTrack.Service.ClientTest (tests) where

import Data.Aeson (Value, object, toJSON, (.=))
import Data.ByteString.Lazy (LazyByteString)
import Data.Either (isLeft)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Client qualified as Client
import FinTrack.Service.Http.Action (Action, Context (..))
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators (Owner (..), ownerHeader, requestIdHeader)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Problem (Failure, Problem (..))
import FinTrack.Service.Problem qualified as Problem
import Network.HTTP.Types (Status, status200, status422, status503)
import Network.Wai
  ( Application
  , rawPathInfo
  , rawQueryString
  , requestHeaders
  , responseLBS
  , responseRaw
  )
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "another service"
    [ testCase "it learns the owner and the identifier of the request" $ do
        seen <- newIORef Nothing
        let service request respond = do
              writeIORef seen (Just request)
              respond (responseLBS status200 [] "{\"a\":1}")
        answer <- asking service $ \client -> Client.get client owner "/orders" [("month", "2026-04")]
        answer @?= Right (object ["a" .= toJSON (1 :: Int)])
        request <- readIORef seen
        fmap rawPathInfo request @?= Just "/orders"
        fmap rawQueryString request @?= Just "?month=2026-04"
        (request >>= lookup requestIdHeader . requestHeaders) @?= Just "the request"
        (request >>= lookup ownerHeader . requestHeaders) @?= Just (Uuid.toASCIIBytes Uuid.nil)
    , testGroup
        "it does not help"
        [ testCase name $ do
            answer <- asking service getValue
            answer @?= Left (Problem.failure unavailable)
        | (name, service) <- failures
        ]
    , testCase "nobody listens" $ do
        client <- Client.new 1 "http://127.0.0.1:1" unavailable
        answer <- Action.run context (getValue client)
        assertBool "refused" (isLeft answer)
    , testCase "any status can be read" $ do
        answer <- asking (always status422 "what is wrong") $ \client ->
          Client.exchange client owner "/orders" [] id
        answer @?= Right (status422, "what is wrong")
    ]
 where
  getValue client = Client.get client owner "/orders" [] :: Action Value
  failures =
    [ ("another status", always status503 "")
    , ("not JSON", always status200 "<html>")
    , ("an answer that breaks in the middle", \_ respond -> respond broken)
    ]
  -- It promises ten bytes, sends one and closes the connection.
  broken =
    responseRaw
      (\_ send -> send "HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n{")
      (responseLBS status503 [] "")

always :: Status -> LazyByteString -> Application
always status content _ respond = respond (responseLBS status [] content)

owner :: Owner
owner = Owner Uuid.nil

unavailable :: Problem
unavailable = Problem 502 "service_unavailable" "A service does not answer"

context :: Context
context = Context{requestId = "the request", logger = Log.silent}

asking :: Application -> (Client.Client -> Action a) -> IO (Either Failure a)
asking service action = testWithApplication (pure service) $ \port -> do
  client <- Client.new 1 (address port) unavailable
  Action.run context (action client)
 where
  address port = "http://127.0.0.1:" <> Text.show port :: Text
