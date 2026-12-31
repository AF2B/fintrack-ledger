-- | What the rules of every input have in common. A failure is the name of a field, never
-- its value: it may be personal.
module FinTrack.Ledger.Check
  ( accept
  , failures
  , checkAll
  , placesOf
  , isText
  , isOptionalText
  , isAmount
  , maximumDescription
  , maximumNote
  , link
  )
where

import Data.Aeson (Key)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (Fields)
import FinTrack.Service.Fields qualified as Fields

-- | Accepts a value whose every field is valid.
accept
  :: [(Text, Bool)]
  -- ^ each field, and whether it is valid
  -> value
  -> Either [Text] value
accept rules value = case failures rules of
  [] -> Right value
  invalid -> Left invalid

-- | The fields that are not valid.
failures :: [(Text, Bool)] -> [Text]
failures rules = [field | (field, isValid) <- rules, not isValid]

-- | Accepts a list whose every item is valid. A failure is the place of an item, such as
-- @goals[3]@.
checkAll
  :: Text
  -- ^ the name of the list
  -> [Maybe item]
  -> Either [Text] [item]
checkAll list items = case [place | (place, Nothing) <- zip (placesOf list) items] of
  [] -> Right (catMaybes items)
  invalid -> Left invalid

-- | The name of each place of a list.
placesOf :: Text -> [Text]
placesOf list = [list <> "[" <> Text.show index <> "]" | index <- [0 :: Int ..]]

-- | Whether a text has something, and no more than a number of letters.
isText :: Int -> Text -> Bool
isText limit text = not (Text.null text) && isOptionalText limit text

-- | Whether a text fits. The database keeps every letter but one, which no keyboard
-- writes.
isOptionalText :: Int -> Text -> Bool
isOptionalText limit text = not (Text.any (== '\0') text) && Text.length text <= limit

-- | Whether an entry can have this amount.
isAmount :: Cents -> Bool
isAmount amount = amount > Money.zero && amount <= Money.maximumAmount

-- | The longest description of an entry, in letters.
maximumDescription :: Int
maximumDescription = 200

-- | The longest note of an entry, in letters.
maximumNote :: Int
maximumNote = 1_000

-- | Reads the identifier of something that an item refers to. The one made of zeros
-- refers to nothing.
link :: Key -> Fields (Maybe UUID)
link name = (\found -> if found == Just Uuid.nil then Nothing else found) <$> Fields.optional name
