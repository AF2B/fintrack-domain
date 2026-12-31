-- | The zip files that hold the parts of a new spreadsheet.
module FinTrack.Table.Archive
  ( Archive
  , signature
  , open
  , hasPart
  , readPart
  )
where

import Codec.Archive.Zip qualified as Zip
import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Maybe (isJust)
import Data.Text qualified as Text
import FinTrack.Table.Sheet (TableError (..))

-- | The parts of a file.
newtype Archive = Archive Zip.Archive

-- | How a zip file starts.
signature :: ByteString
signature = "PK\x03\x04"

-- | The most bytes that one part may take when it expands.
maximumPartBytes :: Int
maximumPartBytes = 64 * 1024 * 1024

-- | Reads the list of the parts.
open :: ByteString -> Either TableError Archive
open = first (Unreadable . Text.pack) . fmap Archive . Zip.toArchiveOrFail . LazyBytes.fromStrict

-- | Tells whether the file has a part with a name.
hasPart :: FilePath -> Archive -> Bool
hasPart name (Archive archive) = isJust (Zip.findEntryByPath name archive)

-- | Reads one part. It never expands beyond the limit, whatever size it claims.
readPart
  :: FilePath
  -- ^ its name
  -> Archive
  -> Either TableError ByteString
readPart name (Archive archive) = do
  entry <-
    maybe (Left (Unreadable ("no part " <> Text.pack name))) Right (Zip.findEntryByPath name archive)
  let content = LazyBytes.toStrict (LazyBytes.take (fromIntegral maximumPartBytes + 1) (expand entry))
  maybe (Left TooLong) Right (content <$ guard (Bytes.length content <= maximumPartBytes))
 where
  expand entry
    | Zip.isEncryptedEntry entry = ""
    | otherwise = Zip.fromEntry entry
