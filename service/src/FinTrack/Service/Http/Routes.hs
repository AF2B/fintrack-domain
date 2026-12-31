{-# LANGUAGE UndecidableInstances #-}

-- | The patterns of the routes, taken from the type of an API. Metrics and logs name a
-- request by them: the raw path may carry an identifier of a person, and each distinct
-- value would create a new series.
module FinTrack.Service.Http.Routes
  ( Route (..)
  , Segment (..)
  , Routes (..)
  , patternOf
  )
where

import Data.ByteString (ByteString)
import Data.List (find, sortOn)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import FinTrack.Service.Http.Combinators (FileBody, FilesBody, JsonBody, Owned)
import GHC.TypeLits (KnownSymbol, Symbol, symbolVal)
import Servant.API

-- | A route of an API.
data Route = Route
  { method :: ByteString
  , segments :: [Segment]
  }

-- | A part of the path of a route: what is written as it is, or the name of a value.
data Segment
  = Literal Text
  | Parameter Text
  deriving stock (Eq)

-- | An API whose routes can be listed.
class Routes api where
  routes :: Proxy api -> [Route]

instance (Routes left, Routes right) => Routes (left :<|> right) where
  routes _ = routes (Proxy @left) <> routes (Proxy @right)

instance (Routes (ToServantApi api)) => Routes (NamedRoutes api) where
  routes _ = routes (Proxy @(ToServantApi api))

instance (ReflectMethod method) => Routes (Verb method status types result) where
  routes _ = [Route{method = reflectMethod (Proxy @method), segments = []}]

instance (ReflectMethod method) => Routes (NoContentVerb method) where
  routes _ = [Route{method = reflectMethod (Proxy @method), segments = []}]

instance (KnownSymbol path, Routes api) => Routes ((path :: Symbol) :> api) where
  routes _ = under (Literal (Text.pack (symbolVal (Proxy @path)))) (Proxy @api)

instance (KnownSymbol name, Routes api) => Routes (Capture' modifiers name a :> api) where
  routes _ = under (Parameter (Text.pack (symbolVal (Proxy @name)))) (Proxy @api)

instance (Routes api) => Routes (Owned :> api) where
  routes _ = routes (Proxy @api)

instance (Routes api) => Routes (JsonBody limit a :> api) where
  routes _ = routes (Proxy @api)

instance (Routes api) => Routes (FileBody limit :> api) where
  routes _ = routes (Proxy @api)

instance (Routes api) => Routes (FilesBody limit :> api) where
  routes _ = routes (Proxy @api)

instance (Routes api) => Routes (QueryParam' modifiers name a :> api) where
  routes _ = routes (Proxy @api)

instance (Routes api) => Routes (Header' modifiers name a :> api) where
  routes _ = routes (Proxy @api)

under :: (Routes api) => Segment -> Proxy api -> [Route]
under segment api = [route{segments = segment : route.segments} | route <- routes api]

-- | The name of the route that answers a request, such as @GET \/orders\/{id}@. A literal
-- wins over a parameter, as in the routing itself.
patternOf
  :: [Route]
  -> ByteString
  -- ^ the method
  -> [Text]
  -- ^ the pieces of the path
  -> Maybe Text
patternOf known method path = render <$> find matches (sortOn countParameters known)
 where
  matches route =
    route.method == method
      && length route.segments == length path
      && and (zipWith accepts route.segments path)
  accepts (Literal literal) piece = literal == piece
  accepts (Parameter _) _ = True
  countParameters route = length [() | Parameter _ <- route.segments]
  render route = decodeUtf8Lenient route.method <> " /" <> Text.intercalate "/" (map segmentText route.segments)
  segmentText = \case
    Literal literal -> literal
    Parameter name -> "{" <> name <> "}"
