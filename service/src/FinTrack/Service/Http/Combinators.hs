{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The parts of a route that every service has and that Servant does not: who owns the
-- data, and bodies with a limit. What a route accepts is all in its type.
module FinTrack.Service.Http.Combinators
  ( Owned
  , Owner (..)
  , ownerHeader
  , JsonBody
  , FileBody
  , FilesBody
  , Upload (..)
  , Id
  , RequestKey
  , failureResponse
  , requestIdHeader
  , requestIdOf
  )
where

import Control.Exception (try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (FromJSON)
import Data.Aeson qualified as Json
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Lazy qualified as LazyBytes
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Kind (Type)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Problem (Failure (..), Problem (..))
import FinTrack.Service.Problem qualified as Problem
import GHC.TypeLits (KnownNat, Nat, natVal)
import Network.HTTP.Types (HeaderName)
import Network.Wai
  ( Request
  , RequestBodyLength (..)
  , getRequestBodyChunk
  , requestBodyLength
  , requestHeaders
  )
import Network.Wai.Parse
  ( FileInfo (..)
  , RequestBodyType (..)
  , RequestParseException
  , getRequestBodyType
  , lbsBackEnd
  , sinkRequestBody
  )
import Servant.API (Capture, Header, (:>))
import Servant.Server
import Servant.Server.Internal
  ( DelayedIO
  , addAuthCheck
  , addBodyCheck
  , delayedFailFatal
  , withRequest
  )

-- | A route that works on the data of one person. The gateway tells who it is.
data Owned

-- | The person who owns the data.
newtype Owner = Owner UUID
  deriving stock (Show)
  deriving newtype (Eq, Ord)

-- | The identifier in the path of a route. One that is not valid names nothing.
type Id = Capture "id" UUID

-- | Names a request that creates something, so that sending it again after a lost answer
-- creates nothing.
type RequestKey = Header "Idempotency-Key" UUID

-- | Where the gateway writes the owner.
ownerHeader :: HeaderName
ownerHeader = "X-Owner-ID"

-- | Where the identifier of the request comes and goes.
requestIdHeader :: HeaderName
requestIdHeader = "X-Request-ID"

instance (HasServer api context) => HasServer (Owned :> api) context where
  type ServerT (Owned :> api) m = Owner -> ServerT api m
  hoistServerWithContext _ context change server = hoistServerWithContext (Proxy @api) context change . server
  route _ context server = route (Proxy @api) context (addAuthCheck server (withRequest ownerOf))
   where
    ownerOf request = case lookup ownerHeader (requestHeaders request) >>= Uuid.fromASCIIBytes of
      Just owner | owner /= Uuid.nil -> pure (Owner owner)
      _ -> refuse request (Problem.failure Problem.unauthenticated)

-- | A body in JSON.
data JsonBody (megabytes :: Nat) (a :: Type)

instance
  (HasServer api context, KnownNat megabytes, FromJSON a)
  => HasServer (JsonBody megabytes a :> api) context
  where
  type ServerT (JsonBody megabytes a :> api) m = a -> ServerT api m
  hoistServerWithContext _ context change server = hoistServerWithContext (Proxy @api) context change . server
  route _ context server = route (Proxy @api) context (addBodyCheck server (pure ()) (const (withRequest decoded)))
   where
    decoded request = do
      content <- limitedBody (Proxy @megabytes) request
      maybe (refuse request (Problem.failure Problem.badRequest)) pure (Json.decodeStrict content)

-- | A body that is the content of a file, whatever its type.
data FileBody (megabytes :: Nat)

instance (HasServer api context, KnownNat megabytes) => HasServer (FileBody megabytes :> api) context where
  type ServerT (FileBody megabytes :> api) m = ByteString -> ServerT api m
  hoistServerWithContext _ context change server = hoistServerWithContext (Proxy @api) context change . server
  route _ context server =
    route
      (Proxy @api)
      context
      (addBodyCheck server (pure ()) (const (withRequest (limitedBody (Proxy @megabytes)))))

-- | A form with many files, all of them under the name @files@, as a browser sends them.
data FilesBody (megabytes :: Nat)

-- | A file of a form.
data Upload = Upload
  { name :: Text
  , content :: ByteString
  }
  deriving stock (Eq, Show)

instance (HasServer api context, KnownNat megabytes) => HasServer (FilesBody megabytes :> api) context where
  type ServerT (FilesBody megabytes :> api) m = [Upload] -> ServerT api m
  hoistServerWithContext _ context change server = hoistServerWithContext (Proxy @api) context change . server
  route _ context server = route (Proxy @api) context (addBodyCheck server (pure ()) (const (withRequest uploads)))
   where
    uploads request = do
      content <- limitedBody (Proxy @megabytes) request
      liftIO (uploadsOf request content)
        >>= maybe (refuse request (Problem.failure Problem.badRequest)) pure

-- | Reads the files of a form. Nothing means that the body is not a form, or is broken.
uploadsOf :: Request -> ByteString -> IO (Maybe [Upload])
uploadsOf request content = case getRequestBodyType request of
  Just (Multipart boundary) -> do
    unread <- newIORef [content]
    let chunk = atomicModifyIORef' unread (\chunks -> (drop 1 chunks, Bytes.concat (take 1 chunks)))
    parsed <- try (sinkRequestBody lbsBackEnd (Multipart boundary) chunk)
    pure $ case parsed of
      Left (_ :: RequestParseException) -> Nothing
      Right (_, files) -> Just [uploadOf file | ("files", file) <- files]
  _ -> pure Nothing
 where
  uploadOf file = Upload{name = decodeUtf8Lenient (fileName file), content = LazyBytes.toStrict (fileContent file)}

-- | Reads the whole body, up to the limit of the route.
limitedBody :: (KnownNat megabytes) => Proxy megabytes -> Request -> DelayedIO ByteString
limitedBody megabytes request = case requestBodyLength request of
  KnownLength size | size > fromIntegral limit -> refuse request (Problem.failure Problem.tooLarge)
  _ -> liftIO (readUpTo limit []) >>= maybe (refuse request (Problem.failure Problem.tooLarge)) pure
 where
  limit = fromInteger (natVal megabytes) * 1024 * 1024 :: Int
  readUpTo left chunks = do
    chunk <- getRequestBodyChunk request
    let remaining = left - Bytes.length chunk
    if
      | Bytes.null chunk -> pure (Just (Bytes.concat (reverse chunks)))
      | remaining < 0 -> pure Nothing
      | otherwise -> readUpTo remaining (chunk : chunks)

refuse :: Request -> Failure -> DelayedIO a
refuse request = delayedFailFatal . failureResponse (requestIdOf request)

-- | The identifier that the request has since it came in.
requestIdOf :: Request -> Text
requestIdOf = maybe "" decodeUtf8Lenient . lookup requestIdHeader . requestHeaders

-- | The answer of a failure.
failureResponse
  :: Text
  -- ^ the identifier of the request
  -> Failure
  -> ServerError
failureResponse request failed =
  ServerError
    { errHTTPCode = failed.problem.status
    , errReasonPhrase = ""
    , errBody = Json.encode (Problem.body request failed) :: LazyBytes.ByteString
    , errHeaders = [("Content-Type", "application/problem+json")]
    }
