-- | The categories that a person has: the built-in ones and their own.
module FinTrack.Ledger.Category
  ( OwnedCategory (..)
  , allCategories
  , Label (..)
  , check
  , checkNew
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Category (Info (..), builtins)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Service.Fields qualified as Fields

-- | A category of a person. A removed one still names old entries, and no new entry may use
-- it.
data OwnedCategory = OwnedCategory
  { info :: Info
  , isRemoved :: Bool
  }
  deriving stock (Eq, Show)

-- | What a person chooses for a category of their own.
data Label = Label
  { name :: Text
  , icon :: Text
  }
  deriving stock (Eq, Show)

-- | Accepts a label that no built-in category has.
checkNew :: Label -> Either Refusal Label
checkNew label = case check label of
  Left fields -> Left (Invalid fields)
  Right checked
    | any (hasSameName checked.name) builtins -> Left Duplicate
    | otherwise -> Right checked

-- | Accepts a label, without the spaces around it and with an icon. A person may have a
-- category older than the built-in one of the same name.
check
  :: Label
  -> Either [Text] Label
  -- ^ the names of the invalid fields, or the label
check label =
  Check.accept
    [("label", Check.isText maximumName name), ("icon", Check.isText maximumIcon icon)]
    Label{name, icon}
 where
  name = Text.strip label.name
  icon = case Text.strip label.icon of
    "" -> "🏷️"
    chosen -> chosen

maximumName :: Int
maximumName = 40

-- | An emoji may take several letters.
maximumIcon :: Int
maximumIcon = 16

hasSameName :: Text -> Info -> Bool
hasSameName name known = Text.toCaseFold name == Text.toCaseFold known.label

-- | The built-in categories and then the ones of a person. A built-in one is out of use
-- while the person has one with its name, created before it existed: nobody sees the same
-- name twice in a list.
allCategories :: [OwnedCategory] -> [OwnedCategory]
allCategories own = [OwnedCategory{info, isRemoved = isReplaced info} | info <- builtins] <> own
 where
  isReplaced info = any (`hasSameName` info) [known.info.label | known <- own, not known.isRemoved]

instance ToJSON OwnedCategory where
  toJSON owned =
    object $
      [ "id" .= owned.info.category
      , "label" .= owned.info.label
      , "icon" .= owned.info.icon
      , "removed" .= owned.isRemoved
      ]
        <> ["income" .= True | owned.info.isIncome]

instance FromJSON Label where
  parseJSON =
    Fields.record "Category" $ Label <$> Fields.withDefault "label" "" <*> Fields.withDefault "icon" ""
