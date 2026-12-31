-- | Compares the names that people give to columns, sheets and categories.
module FinTrack.Table.Name
  ( fold
  )
where

import Data.Char (GeneralCategory (NonSpacingMark), generalCategory, isAlpha, isNumber, toLower)
import Data.List (mapAccumL)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Normalize (NormalizationMode (NFD), normalize)

-- | Reduces a name to what matters to compare it: @Valor (R$)@, @valor@ and @VALOR:@
-- are all @valor@, and @Descrição@ is @descricao@. What is in parentheses is left out.
fold :: Text -> Text
fold =
  Text.unwords
    . Text.words
    . Text.pack
    . catMaybes
    . snd
    . mapAccumL step 0
    . Text.unpack
    . normalize NFD

-- | Takes one letter, knowing how many parentheses are open before it.
step :: Int -> Char -> (Int, Maybe Char)
step depth letter
  | letter == '(' = (depth + 1, Nothing)
  | letter == ')' && depth > 0 = (depth - 1, Nothing)
  | depth > 0 || generalCategory letter == NonSpacingMark = (depth, Nothing)
  | isAlpha letter || isNumber letter = (depth, Just (toLower letter))
  | otherwise = (depth, Just ' ')
