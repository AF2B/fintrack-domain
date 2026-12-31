{-# LANGUAGE TypeFamilies #-}

-- | Routes that answer with a file.
module FinTrack.Service.Http.File
  ( SendFile
  , File (..)
  , Purpose (..)
  , excel
  )
where

import Data.ByteString (ByteString)
import Data.ByteString.Lazy (LazyByteString)
import Data.Char (isAscii, isControl)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import FinTrack.Service.Http.Routes (Routes (..))
import FinTrack.Service.Http.Routes qualified as Routes
import Network.HTTP.Types (hContentType, methodGet, status200, urlEncode)
import Network.Wai (responseLBS)
import Servant.Server hiding (respond)
import Servant.Server.Internal
  ( RouteResult (..)
  , addMethodCheck
  , leafRouter
  , methodCheck
  , runAction
  )

-- | The end of a route whose answer is a 'File'.
data SendFile

-- | A file to send.
data File = File
  { name :: Text
  , mediaType :: ByteString
  , purpose :: Purpose
  , content :: LazyByteString
  }

-- | What the browser does with a file.
data Purpose
  = Download
  | -- | open it in the page
    Show

instance HasServer SendFile context where
  type ServerT SendFile m = m File
  hoistServerWithContext _ _ change = change
  route _ _ action = leafRouter $ \environment request respond ->
    runAction
      (action `addMethodCheck` methodCheck methodGet request)
      environment
      request
      respond
      (Route . answer)
   where
    answer file =
      responseLBS
        status200
        [ (hContentType, file.mediaType)
        , ("Content-Disposition", disposition file)
        , ("X-Content-Type-Options", "nosniff")
        , ("Cache-Control", "private, no-store")
        ]
        file.content

instance Routes SendFile where
  routes _ = [Routes.Route{method = methodGet, segments = []}]

-- | Names the file twice, as RFC 6266 recommends: only the second form holds every
-- letter, and old programs only read the first.
disposition :: File -> ByteString
disposition file = purpose <> "; filename=\"" <> encodeUtf8 plain <> "\"" <> exact
 where
  purpose = case file.purpose of
    Download -> "attachment"
    Show -> "inline"
  plain = Text.map (\letter -> if isPlain letter then letter else '_') file.name
  exact = if plain == file.name then "" else "; filename*=UTF-8''" <> urlEncode True (encodeUtf8 file.name)
  isPlain letter = isAscii letter && not (isControl letter) && letter `notElem` ['"', '\\']

-- | The type of a file of Excel.
excel :: ByteString
excel = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
