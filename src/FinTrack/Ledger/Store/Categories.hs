{-# LANGUAGE MultilineStrings #-}

-- | Keeps the categories that a person creates.
module FinTrack.Ledger.Store.Categories
  ( categories
  , create
  , remove

    -- * Backup
  , selectAll
  , insertAll
  )
where

import Control.Monad (void)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Category (Category (..), Info (..), customKey)
import FinTrack.Ledger.Category (Label (..), OwnedCategory (..))
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Service.Database (Database, Query)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | The categories that the owner created, by name, the removed ones included.
categories :: Database -> Owner -> IO [OwnedCategory]
categories database = Database.run database . selectAll

-- | Records a category.
create :: Database -> Owner -> Label -> IO (Either Refusal OwnedCategory)
create database owner label = change database owner $ do
  key <-
    Database.theRow
      "INSERT INTO categories (owner_id, label, icon) VALUES ($1, $2, $3) RETURNING id"
      (Database.value owner <> Database.value label.name <> Database.value label.icon)
      Database.column
      `Database.whenUnique` Duplicate
  pure (owned key label.name label.icon False)

-- | Takes a category out of use, and keeps its name for the entries that have it.
remove :: Database -> Owner -> UUID -> IO (Either Refusal ())
remove database owner key =
  change database owner . changesOne $
    Database.execute
      "UPDATE categories SET removed = true WHERE owner_id = $1 AND id = $2 AND NOT removed"
      (Database.value owner <> Database.value key)

-- | Every category that the owner created, by name.
selectAll :: Owner -> Query [OwnedCategory]
selectAll owner =
  Database.rows
    "SELECT id, label, icon, removed FROM categories WHERE owner_id = $1 ORDER BY lower(label), id"
    (Database.value owner)
    (owned <$> Database.column <*> Database.column <*> Database.column <*> Database.column)

-- | Records categories as they are.
insertAll :: Owner -> [OwnedCategory] -> Query ()
insertAll owner items =
  void $
    Database.execute
      """
      INSERT INTO categories (owner_id, id, label, icon, removed)
      SELECT $1, * FROM unnest($2::uuid[], $3::text[], $4::text[], $5::boolean[])
      """
      ( Database.value owner
          <> Database.many (mapMaybe (customKey . (.info.category)) items)
          <> Database.many (map (.info.label) items)
          <> Database.many (map (.info.icon) items)
          <> Database.many (map (.isRemoved) items)
      )

owned :: UUID -> Text -> Text -> Bool -> OwnedCategory
owned key label icon isRemoved =
  OwnedCategory{info = Info{category = Custom key, label, icon, isIncome = False}, isRemoved}
