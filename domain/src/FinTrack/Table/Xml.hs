-- | Walks an XML text from the start to the end, without keeping it in memory as a tree.
module FinTrack.Table.Xml
  ( Event (..)
  , Attributes
  , attribute
  , walk
  )
where

import Control.Exception (displayException)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Bytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import FinTrack.Table.Entity qualified as Entity
import FinTrack.Table.Sheet (TableError (..))
import Xeno.SAX qualified as Xeno

-- | What the walk finds. The names come without the prefix of their namespace.
data Event
  = Start ByteString Attributes
  | End ByteString
  | Characters Text

-- | The attributes of an element.
type Attributes = [(ByteString, ByteString)]

-- | The value of an attribute; empty when the element does not have it.
attribute :: ByteString -> Attributes -> Text
attribute name = maybe "" (Entity.decodeXml . decodeUtf8Lenient) . lookup name

data Walk state = Walk
  { state :: Either TableError state
  , element :: ByteString
  , attributes :: Attributes
  }

-- | Gives every event of a text, in order, to a function that keeps a state.
walk
  :: (state -> Event -> Either TableError state)
  -- ^ what to do with each event; an error stops the reading
  -> state
  -- ^ the state before the first one
  -> ByteString
  -- ^ the text, in UTF-8
  -> Either TableError state
walk step initial content =
  either
    (Left . Unreadable . Text.pack . displayException)
    (.state)
    (Xeno.fold open attributeOf start characters end literal walked content)
 where
  walked = Walk{state = Right initial, element = "", attributes = []}
  open current name = current{element = withoutPrefix name, attributes = []}
  attributeOf current name value = current{attributes = (withoutPrefix name, value) : current.attributes}
  start current _ = current `on` Start current.element current.attributes
  characters current text
    | Bytes.null text = current
    | otherwise = current `on` Characters (Entity.decodeXml (decodeUtf8Lenient text))
  end current name = current `on` End (withoutPrefix name)
  literal current text = current `on` Characters (decodeUtf8Lenient text)
  on current event =
    let !next = current.state >>= (`step` event)
     in current{state = next}

withoutPrefix :: ByteString -> ByteString
withoutPrefix name = maybe name (\position -> Bytes.drop (position + 1) name) (Bytes.elemIndex ':' name)
