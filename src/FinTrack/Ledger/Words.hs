-- | Compares what people and banks write in a hurry.
module FinTrack.Ledger.Words
  ( plain
  , nameOf
  , merchantOf
  )
where

import Data.Char (GeneralCategory (NonSpacingMark), generalCategory, isAlpha)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Normalize (NormalizationMode (NFD), normalize)

-- | A text in lower case and without accents, so that @farmacia@ finds @Farmácia@.
plain :: Text -> Text
plain = Text.filter ((/= NonSpacingMark) . generalCategory) . normalize NFD . Text.toLower

-- | A name without case, accents and repeated spaces.
nameOf :: Text -> Text
nameOf = plain . Text.unwords . Text.words

-- | Reduces a description to its words. Banks add numbers to the name of a store, and
-- they change every time: @UBER *TRIP 8842@ is @uber trip@.
merchantOf :: Text -> Text
merchantOf = Text.unwords . filter (not . Text.null) . Text.split (not . isAlpha) . plain
