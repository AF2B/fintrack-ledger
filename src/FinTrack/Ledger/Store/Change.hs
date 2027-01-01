{-# LANGUAGE MultilineStrings #-}

-- | How the data of an owner changes, and what a change checks before it writes.
module FinTrack.Ledger.Store.Change
  ( change
  , changeOrTry
  , changesOne
  , startJournalOver

    -- * What refuses a change
  , checkPlace
  , checkCategory
  , checkAccounts
  , checkOpen
  , checkEditable
  )
where

import Control.Monad (unless, void, when)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (for_)
import Data.Maybe (catMaybes)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Month)
import FinTrack.Category (Category, customKey)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Service.Database (Database, Keeping, Query, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Changes the data of an owner, one change at a time. Whatever removed an entry for good,
-- its receipt and its coupon go along.
change :: Database -> Owner -> Write Refusal a -> IO (Either Refusal a)
change database owner action =
  Database.writeFor database owner (action <* Database.query (dropOld owner))

-- | Changes the data of an owner, or only finds out whether the change is possible.
changeOrTry :: Keeping -> Database -> Owner -> Write Refusal () -> IO (Either Refusal ())
changeOrTry keeping database owner action =
  Database.writeOrTry keeping database owner (action <* Database.query (dropOld owner))

-- | Drops what nobody can come back to.
dropOld :: Owner -> Query ()
dropOld owner = do
  _ <-
    Database.execute
      "DELETE FROM entry_changes WHERE owner_id = $1 AND changed_at < now() - interval '1 year'"
      (Database.value owner)
  dropLoose owner

-- | Forgets every change of the entries, and keeps none until the end of this one. Whoever
-- erases everything, or brings a backup, leaves nothing behind.
startJournalOver :: Owner -> Query ()
startJournalOver owner = do
  Database.script "SET LOCAL fintrack.journal = 'off'"
  _ <- Database.execute "DELETE FROM entry_changes WHERE owner_id = $1" (Database.value owner)
  void $
    Database.execute
      """
      INSERT INTO entry_journals (owner_id, known_since) VALUES ($1, now())
      ON CONFLICT (owner_id) DO UPDATE SET known_since = excluded.known_since
      """
      (Database.value owner)

-- | Drops the receipts and the coupons that no entry refers to. A deleted entry still
-- does, because it can come back.
dropLoose :: Owner -> Query ()
dropLoose owner =
  for_ ["receipts", "coupons"] $ \table ->
    Database.execute
      ( "DELETE FROM "
          <> table
          <> " AS file\n"
          <> """
             WHERE owner_id = $1
               AND NOT EXISTS (SELECT FROM transactions
                   WHERE owner_id = file.owner_id AND id = file.transaction_id)
               AND NOT EXISTS (SELECT FROM deleted_transactions
                   WHERE owner_id = file.owner_id AND id = file.transaction_id)
             """
      )
      (Database.value owner)

-- | Runs a statement about one line, which must be there.
changesOne :: Query Int -> Write Refusal ()
changesOne statement = do
  changed <- Database.query statement
  when (changed == 0) (Database.refuse NotFound)

-- | Refuses a category or an account that the owner never had.
checkPlace :: Owner -> Category -> Maybe UUID -> Write Refusal ()
checkPlace owner category account = do
  checkCategory owner category
  checkAccounts owner [account]

-- | Refuses a custom category that the owner never had.
checkCategory :: Owner -> Category -> Write Refusal ()
checkCategory owner category = for_ (customKey category) $ \key -> do
  exists <-
    Database.query $
      Database.theRow
        "SELECT EXISTS (SELECT 1 FROM categories WHERE owner_id = $1 AND id = $2)"
        (Database.value owner <> Database.value key)
        Database.column
  unless exists (Database.refuse (Invalid ["category"]))

-- | Refuses an account that the owner never had. No account is always accepted.
checkAccounts :: Owner -> [Maybe UUID] -> Write Refusal ()
checkAccounts owner accounts = unless (null wanted) $ do
  found <-
    Database.query $
      Database.theRow
        "SELECT count(*) FROM accounts WHERE owner_id = $1 AND id = ANY($2)"
        (Database.value owner <> Database.many wanted)
        Database.column
  when (found /= length wanted) (Database.refuse (Invalid ["account"]))
 where
  wanted = nubOrd (catMaybes accounts)

-- | Refuses to write in a closed month.
checkOpen :: Owner -> [Month] -> Write Refusal ()
checkOpen owner months = do
  isClosed <-
    Database.query $
      Database.theRow
        "SELECT EXISTS (SELECT 1 FROM archives WHERE owner_id = $1 AND month = ANY($2))"
        (Database.value owner <> Database.many (nubOrd months))
        Database.column
  when isClosed (Database.refuse MonthClosed)

-- | Refuses entries when one of them does not exist or is archived.
checkEditable
  :: Owner
  -> [UUID]
  -- ^ each one once
  -> Write Refusal ()
checkEditable owner identifiers = do
  (found, isArchived) <-
    Database.query $
      Database.theRow
        """
        SELECT count(*), coalesce(bool_or(archive_id IS NOT NULL), false)
        FROM transactions
        WHERE owner_id = $1 AND id = ANY($2)
        """
        (Database.value owner <> Database.many identifiers)
        ((,) <$> Database.column <*> Database.column)
  when isArchived (Database.refuse MonthClosed)
  when (found /= length identifiers) (Database.refuse NotFound)
