-- | Finds the category of an entry by its description.
module FinTrack.Ledger.Suggestion
  ( CategoryUse (..)
  , Suggestions
  , learn
  , suggest
  )
where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Calendar (Date)
import FinTrack.Category (Builtin (Other), Category (..), Info (..))
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Category (OwnedCategory (..))
import FinTrack.Ledger.Keyword (usualCategory)
import FinTrack.Ledger.Words (merchantOf)

-- | How often a person gave a category to a description.
data CategoryUse = CategoryUse
  { description :: Text
  , direction :: Direction
  , category :: Category
  , count :: Int
  , lastUse :: Date
  }

-- | What the person did before, which wins over what a word usually means.
data Suggestions = Suggestions
  { learned :: Map (Text, Direction) Category
  -- ^ by store
  , inUse :: Map Category Category
  -- ^ the categories that a new entry may have. A built-in one that the person replaced leads
  -- to the one that took its place.
  }

-- | Learns from the entries that a person already has.
learn
  :: [CategoryUse]
  -- ^ every description and category in use, in any order
  -> [OwnedCategory]
  -- ^ every category of the person, the removed ones included
  -> Suggestions
learn uses categories = Suggestions{learned = Map.mapMaybe favorite byStore, inUse}
 where
  inUse = replacements categories
  -- The many descriptions of a store count together.
  byStore =
    Map.fromListWith
      (Map.unionWith (<>))
      [ ((merchant, use.direction), Map.singleton category Habit{count = use.count, lastUse = use.lastUse})
      | use <- uses
      , let merchant = merchantOf use.description
      , not (Text.null merchant)
      , Just category <- [Map.lookup use.category inUse]
      ]

-- | How often one category was given to a store.
data Habit = Habit
  { count :: Int
  , lastUse :: Date
  }

instance Semigroup Habit where
  left <> right = Habit{count = left.count + right.count, lastUse = max left.lastUse right.lastUse}

-- | The most common category, and the latest one when two are as common.
favorite :: Map Category Habit -> Maybe Category
favorite habits =
  fst
    <$> listToMaybe
      ( sortOn
          (\(category, habit) -> (Down habit.count, Down habit.lastUse, Category.code category))
          (Map.toList habits)
      )

replacements :: [OwnedCategory] -> Map Category Category
replacements categories =
  Map.fromList
    (mapMaybe (\known -> (known.info.category,) <$> Map.lookup (nameOf known) current) categories)
 where
  current = Map.fromList [(nameOf known, known.info.category) | known <- categories, not known.isRemoved]
  nameOf known = Text.toLower known.info.label

-- | The category that an entry probably has, or 'Other' when nothing tells.
suggest :: Suggestions -> Direction -> Text -> Category
suggest suggestions direction description =
  case Map.lookup (merchant, direction) suggestions.learned of
    Just category -> category
    Nothing -> fromMaybe (Builtin Other) usual
 where
  merchant = merchantOf description
  usual = usualCategory direction merchant >>= \found -> Map.lookup (Builtin found) suggestions.inUse
