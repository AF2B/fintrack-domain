-- | Characters written as entities, such as @&amp;@ and @&#231;@.
module FinTrack.Table.Entity
  ( decodeXml
  , decodeHtml
  )
where

import Data.Char (chr, isAlphaNum, isDigit, isHexDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Read qualified as Read
import Text.HTML.TagSoup.Entity (lookupNamedEntity)

-- | Decodes the entities that every XML text knows.
decodeXml :: Text -> Text
decodeXml = decode (`lookup` [("amp", "&"), ("lt", "<"), ("gt", ">"), ("quot", "\""), ("apos", "'")])

-- | Decodes the entities of HTML that end with a semicolon. HTML also accepts some
-- without it, but there the text is of who did not escape it: @B&REG LTDA@.
decodeHtml :: Text -> Text
decodeHtml = decode (fmap Text.pack . lookupNamedEntity . (<> ";") . Text.unpack)

decode :: (Text -> Maybe Text) -> Text -> Text
decode named text
  | Text.null rest = text
  | otherwise = Text.concat (before : go rest)
 where
  (before, rest) = Text.break (== '&') text
  go current
    | Text.null current = []
    | otherwise =
        let (name, end) = Text.span isNameLetter (Text.drop 1 current)
            (plain, following) = Text.break (== '&') (Text.drop 1 current)
         in case Text.stripPrefix ";" end >>= \after -> (,after) <$> valueOf named name of
              Just (value, after) -> let (text', next) = Text.break (== '&') after in value : text' : go next
              Nothing -> "&" : plain : go following
  isNameLetter letter = isAlphaNum letter || letter == '#'

valueOf :: (Text -> Maybe Text) -> Text -> Maybe Text
valueOf named name = case Text.stripPrefix "#" name of
  Nothing -> named name
  Just number
    | Just hexadecimal <- Text.stripPrefix "x" (Text.toLower number) ->
        character isHexDigit Read.hexadecimal hexadecimal
    | otherwise -> character isDigit Read.decimal number

-- | A character by its number, which no text needs more than seven digits to write.
character :: (Char -> Bool) -> Read.Reader Int -> Text -> Maybe Text
character isAccepted reader digits
  | Text.null digits || Text.length digits > 7 || not (Text.all isAccepted digits) = Nothing
  | otherwise = case reader digits of
      Right (code, "") | code > 0 && code <= 0x10FFFF -> Just (Text.singleton (chr code))
      _ -> Nothing
