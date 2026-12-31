-- | Talks to a whole service inside a test, database included, as its callers do.
module FinTrack.Service.Testing
  ( -- * Running a service
    withTestDatabase
  , quietService

    -- * Asking
  , Person (..)
  , newPerson
  , Reply (..)
  , get
  , post
  , put
  , delete
  , send
  , sendFile
  , sendFiles

    -- * Checking
  , expect
  , bodyOf
  , jsonOf
  , at
  , codeOf
  , fieldsOf
  , (./)
  )
where

import Control.Monad (void)
import Data.Aeson (FromJSON, Value (..), decode, encode)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Database (Database)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http (Service (..))
import FinTrack.Service.Http.Combinators (ownerHeader)
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Log qualified as Log
import FinTrack.Service.Metrics qualified as Metrics
import FinTrack.Service.Migration (Migration)
import FinTrack.Service.Migration qualified as Migration
import Network.HTTP.Types (Method, RequestHeaders, ResponseHeaders, statusCode)
import Network.Wai
  ( Application
  , RequestBodyLength (..)
  , requestBodyLength
  , requestHeaders
  , requestMethod
  )
import Network.Wai.Test
  ( SRequest (..)
  , SResponse (..)
  , defaultRequest
  , runSession
  , setPath
  , srequest
  )
import System.Environment (lookupEnv)
import System.IO (stderr)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase)

-- | Builds the tests that need a database, with its tables ready. They are only named when
-- @TEST_DATABASE_URL@ names no database, so that nobody thinks that they ran.
withTestDatabase
  :: [Migration]
  -> (Database -> IO TestTree)
  -> (TestTree -> IO ())
  -- ^ runs the tests
  -> IO ()
withTestDatabase migrations build runTests =
  lookupEnv "TEST_DATABASE_URL" >>= \case
    Nothing -> do
      putStrLn "TEST_DATABASE_URL is not set: the tests of the database are left out"
      runTests (testCase "the database was not tested" (pure ()))
    Just url -> Database.withDatabase (Text.pack url) $ \database -> do
      Migration.migrate database migrations >>= either (fail . show) pure
      build database >>= runTests

-- | A service that only writes to the log what broke.
quietService :: IO Service
quietService = do
  metrics <- Metrics.new
  logger <- Log.toHandle Log.Error stderr
  pure Service{logger, metrics, timeLimit = 30}

-- | Somebody who uses a service.
data Person = Person
  { application :: Application
  , owner :: UUID
  }

-- | Somebody new, who has nothing yet.
newPerson :: Application -> IO Person
newPerson application = Person application <$> Identifier.new

-- | What a service answered.
data Reply = Reply
  { status :: Int
  , headers :: ResponseHeaders
  , body :: LazyByteString
  }

-- | Asks for a resource.
get :: Person -> Text -> IO Reply
get person path = send person "GET" path [] ""

-- | Sends a value to be created.
post :: Person -> Text -> Value -> IO Reply
post person path = send person "POST" path [] . encode

-- | Sends a value to be stored at an address.
put :: Person -> Text -> Value -> IO Reply
put person path = send person "PUT" path [] . encode

-- | Asks for the removal of a resource.
delete :: Person -> Text -> IO Reply
delete person path = send person "DELETE" path [] ""

-- | Sends the content of a file as the body.
sendFile :: Person -> Method -> Text -> LazyByteString -> IO Reply
sendFile person method path = send person method path []

-- | Sends files, each one with its name, as the form of a browser does.
sendFiles :: Person -> Text -> [(Text, LazyByteString)] -> IO Reply
sendFiles person path files =
  send
    person
    "POST"
    path
    [("Content-Type", "multipart/form-data; boundary=limit")]
    (foldMap part files <> "--limit--\r\n")
 where
  part (name, content) =
    "--limit\r\nContent-Disposition: form-data; name=\"files\"; filename=\""
      <> LazyBytes.fromStrict (encodeUtf8 name)
      <> "\"\r\n\r\n"
      <> content
      <> "\r\n"

-- | Sends any request.
send
  :: Person
  -> Method
  -> Text
  -- ^ the path, with its query
  -> RequestHeaders
  -> LazyByteString
  -> IO Reply
send person method path headers content = do
  response <- runSession (srequest (SRequest request content)) person.application
  pure
    Reply
      { status = statusCode (simpleStatus response)
      , headers = simpleHeaders response
      , body = simpleBody response
      }
 where
  request =
    setPath
      defaultRequest
        { requestMethod = method
        , requestHeaders = (ownerHeader, Uuid.toASCIIBytes person.owner) : headers
        , requestBodyLength = KnownLength (fromIntegral (LazyBytes.length content))
        }
      (encodeUtf8 path :: ByteString)

-- | Checks the status of an answer.
expect :: Int -> IO Reply -> Assertion
expect status asking = void (replyWith status asking)

replyWith :: Int -> IO Reply -> IO Reply
replyWith status asking = do
  reply <- asking
  if reply.status == status
    then pure reply
    else
      assertFailure
        ("expected " <> show status <> " but got " <> show reply.status <> ": " <> show reply.body)

-- | The body of a good answer, whatever it is.
bodyOf :: IO Reply -> IO LazyByteString
bodyOf asking = do
  reply <- asking
  (.body) <$> replyWith (if reply.status == 201 then 201 else 200) (pure reply)

-- | The body of a good answer, in JSON.
jsonOf :: (FromJSON a) => IO Reply -> IO a
jsonOf asking = bodyOf asking >>= maybe (assertFailure "the body is not what was expected") pure . decode

-- | The code of a refusal.
codeOf :: IO Reply -> IO (Int, Maybe Text)
codeOf asking = do
  reply <- asking
  pure (reply.status, decode reply.body >>= textOf . at ["code"])
 where
  textOf = \case
    String text -> Just text
    _ -> Nothing

-- | The names of the fields that a refusal tells.
fieldsOf :: IO Reply -> IO (Int, [Value])
fieldsOf asking = do
  reply <- asking
  pure . (reply.status,) $ case at ["fields"] <$> decode reply.body of
    Just (Array fields) -> toList fields
    _ -> []

-- | A value inside another one. A name chooses a field, and a number chooses an item. What
-- does not exist is null.
at :: [Text] -> Value -> Value
at path value = foldl' step value path
 where
  step (Object fields) name = fromMaybe Null (KeyMap.lookup (Key.fromText name) fields)
  step (Array items) index | [(place, "")] <- reads (Text.unpack index) = case drop place (toList items) of
    item : _ -> item
    [] -> Null
  step _ _ = Null

-- | Reads a path such as @goals.0.name@ in a value.
(./) :: Value -> Text -> Value
value ./ path = at (Text.splitOn "." path) value

infixl 8 ./
