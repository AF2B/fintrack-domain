module FinTrack.Service.HttpTest (tests) where

import Control.Concurrent (threadDelay)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Foldable (for_)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import FinTrack.Service.Http (Health, Service (..), application, health, refusing, surrounded)
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Http.Routes (patternOf, routes)
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Metrics (Metrics)
import FinTrack.Service.Metrics qualified as Metrics
import FinTrack.Service.Problem (LineError (..), Place (..))
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Network.HTTP.Types (Method, RequestHeaders, statusCode)
import Network.Wai (requestHeaders, requestMethod)
import Network.Wai.Test
import Servant.API
import Servant.Server.Generic (AsServerT)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

type Api = Health :<|> NamedRoutes OrderRoutes

data OrderRoutes mode = OrderRoutes
  { find :: mode :- Owned :> "orders" :> Id :> Get '[JSON] Text
  , recent
      :: mode
        :- Owned :> "orders" :> "recent" :> QueryParam' '[Required, Strict] "count" Int :> Get '[JSON] Int
  , create :: mode :- Owned :> "orders" :> RequestKey :> JsonBody 1 [Int] :> PostCreated '[JSON] Int
  , upload :: mode :- Owned :> "files" :> FileBody 2 :> Put '[JSON] Int
  , import' :: mode :- Owned :> "imports" :> FilesBody 1 :> Post '[JSON] [Text]
  , search :: mode :- "search" :> QueryParam "limit" Int :> Get '[JSON] (Maybe Int)
  , break' :: mode :- "break" :> Get '[JSON] Int
  , wait :: mode :- "wait" :> Get '[JSON] Int
  }
  deriving stock (Generic)

orders :: OrderRoutes (AsServerT Action)
orders =
  OrderRoutes
    { find = \_ _ -> Action.refuse Problem.notFound
    , recent = \_ count -> pure count
    , create = \_ _ numbers ->
        if null numbers
          then
            Action.refuseWith
              (Problem.invalidLines (replicate 200 LineError{place = InFile "a.csv", line = 2, column = "Valor"}))
          else pure (sum numbers)
    , upload = \_ content -> pure (Bytes.length content)
    , import' = \_ files -> pure [Text.show (file.name, Bytes.length file.content) | file <- files]
    , search = pure
    , break' = liftIO (fail "the password is s3cret")
    , wait = liftIO (threadDelay 5_000_000) >> pure 1
    }

tests :: TestTree
tests = withResource Metrics.new (const (pure ())) $ \metrics ->
  testGroup
    "requests"
    [ testCase "who does not tell the owner is refused" $ do
        for_ [[], [(ownerHeader, "x")], [(ownerHeader, "00000000-0000-0000-0000-000000000000")]] $ \headers ->
          answers metrics "GET" ("/orders/" <> order) headers "" 401 "unauthenticated"
    , testCase "an identifier that is not valid names nothing" $ do
        answers metrics "GET" "/orders/x" owner "" 404 "not_found"
        answers metrics "GET" "/nothing" owner "" 404 "not_found"
    , testCase "what cannot be read is refused" $ do
        answers metrics "GET" "/orders/recent" owner "" 400 "invalid_request"
        answers metrics "GET" "/orders/recent?count=x" owner "" 400 "invalid_request"
        answers metrics "POST" "/orders" (("Idempotency-Key", "x") : owner) "[1]" 400 "invalid_request"
        for_ ["", "{", "[1]]", "[\"1\"]"] $ \body -> answers metrics "POST" "/orders" owner body 400 "invalid_request"
    , testCase "a body has a limit for each route" $ do
        answers metrics "POST" "/orders" owner (LazyBytes.replicate (1024 * 1024 + 1) 32) 413 "too_large"
        answers metrics "PUT" "/files" owner (LazyBytes.replicate (2 * 1024 * 1024) 32) 200 "2097152"
        answers metrics "PUT" "/files" owner (LazyBytes.replicate (2 * 1024 * 1024 + 1) 32) 413 "too_large"
    , testCase "a form carries files with their names" $ do
        let form = [("Content-Type", "multipart/form-data; boundary=limit")] <> owner
            file name content =
              "--limit\r\nContent-Disposition: form-data; name=\"files\"; filename=\""
                <> name
                <> "\"\r\n\r\n"
                <> content
                <> "\r\n"
            large = LazyBytes.replicate (1024 * 1024) 32
        answers
          metrics
          "POST"
          "/imports"
          form
          (file "a.csv" "12" <> file "b.csv" "" <> "--limit--\r\n")
          200
          "a.csv"
        answers metrics "POST" "/imports" form "--limit--\r\n" 200 "[]"
        answers metrics "POST" "/imports" form (file "a.csv" large <> "--limit--\r\n") 413 "too_large"
    , testCase "an empty value is the same as an absent one" $ do
        answers metrics "GET" "/search?limit=" [] "" 200 "null"
        answers metrics "GET" "/search?limit=3" [] "" 200 "3"
        answers metrics "POST" "/orders" (("Idempotency-Key", "") : owner) "[1]" 201 "1"
    , testCase "a good request is answered" $ do
        answers metrics "POST" "/orders" owner "[1,2]" 201 "3"
        answers metrics "GET" "/orders/recent?count=7" owner "" 200 "7"
        answers metrics "DELETE" "/files" owner "" 405 ""
    , testCase "at most a hundred lines are told" $ do
        response <- ask metrics "POST" "/orders" owner "[]"
        Text.count "a.csv" (bodyText response) @?= 100
    , testCase "a failure of the service keeps its cause" $ do
        answers metrics "GET" "/break" [] "" 500 "internal_error"
        response <- ask metrics "GET" "/break" [] ""
        assertBool "no detail leaves" (not ("s3cret" `Text.isInfixOf` bodyText response))
    , testCase "a slow action does not hold the request" $
        answers metrics "GET" "/wait" [] "" 503 "unavailable"
    , testCase "a valid identifier of the request is kept" $ do
        kept <- ask metrics "GET" "/break" [(requestIdHeader, order)] ""
        lookup requestIdHeader (simpleHeaders kept) @?= Just order
        assertBool "and it is in the refusal" (decodeUtf8Lenient order `Text.isInfixOf` bodyText kept)
        replaced <- ask metrics "GET" "/healthz" [(requestIdHeader, "x")] ""
        assertBool
          "a wrong one is replaced"
          (lookup requestIdHeader (simpleHeaders replaced) `notElem` [Nothing, Just "x"])
    , testCase "the health does not depend on the database" $ do
        answers metrics "GET" "/healthz" [] "" 204 ""
        answers metrics "GET" "/readyz" [] "" 503 "unavailable"
    , testCase "a route is named by its pattern" $ do
        let named = patternOf (routes (Proxy @Api))
        named "GET" ["orders", "123"] @?= Just "GET /orders/{id}"
        named "GET" ["orders", "recent"] @?= Just "GET /orders/recent"
        named "GET" ["orders"] @?= Nothing
    , testCase "a program may refuse what no API answers" $ do
        metrics' <- metrics
        let service = Service{logger = Log.silent, metrics = metrics', timeLimit = 1}
            program = surrounded service (\_ _ -> Just "/anything") (refusing Problem.tooLarge)
        response <-
          runSession
            (request (setPath defaultRequest{requestHeaders = [(requestIdHeader, order)]} "/x"))
            program
        statusCode (simpleStatus response) @?= 413
        assertBool "with its identifier" (decodeUtf8Lenient order `Text.isInfixOf` bodyText response)
    , testCase "the metrics count by route" $ do
        _ <- ask metrics "GET" ("/orders/" <> order) owner ""
        response <- runSession (request (setPath defaultRequest "/metrics")) Metrics.application
        assertBool
          "one series for each pattern"
          ("route=\"GET /orders/{id}\",status=\"404\"" `Text.isInfixOf` bodyText response)
    ]
 where
  owner = [(ownerHeader, order)]

order :: ByteString
order = "0199a1b2-0000-7000-8000-000000000001"

answers
  :: IO Metrics
  -> Method
  -> ByteString
  -> RequestHeaders
  -> LazyBytes.ByteString
  -> Int
  -> Text
  -> Assertion
answers metrics method path headers body status text = do
  response <- ask metrics method path headers body
  statusCode (simpleStatus response) @?= status
  assertBool (show (simpleBody response)) (text `Text.isInfixOf` bodyText response)

ask :: IO Metrics -> Method -> ByteString -> RequestHeaders -> LazyBytes.ByteString -> IO SResponse
ask getMetrics method path headers body = do
  metrics <- getMetrics
  let service = Service{logger = Log.silent, metrics, timeLimit = 1}
      base = setPath defaultRequest{requestMethod = method, requestHeaders = headers} path
  runSession
    (srequest (SRequest base body))
    (application service (Proxy @Api) (health (Just (pure False)) :<|> orders))

bodyText :: SResponse -> Text
bodyText = decodeUtf8Lenient . LazyBytes.toStrict . simpleBody
