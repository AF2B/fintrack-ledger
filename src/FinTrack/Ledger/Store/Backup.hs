{-# LANGUAGE MultilineStrings #-}

-- | Reads and replaces everything that an owner has.
module FinTrack.Ledger.Store.Backup
  ( backup
  , restore
  )
where

import Control.Monad (void)
import Data.Foldable (for_)
import FinTrack.Ledger.Backup (Backup (..), BackupTransaction (..), RecurringLink (..))
import FinTrack.Ledger.Entry (Transaction (..))
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Accounts qualified as Accounts
import FinTrack.Ledger.Store.Archives qualified as Archives
import FinTrack.Ledger.Store.Categories qualified as Categories
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Coupons qualified as Coupons
import FinTrack.Ledger.Store.Entries (forgetDeleted)
import FinTrack.Ledger.Store.Line (NewLine (..))
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Ledger.Store.Receipts qualified as Receipts
import FinTrack.Ledger.Store.Recurring qualified as Recurring
import FinTrack.Service.Database (Database, Keeping, Query)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Everything that the owner has, as of a single moment.
backup :: Database -> Owner -> IO Backup
backup database owner =
  Database.run database $
    Backup
      <$> Categories.selectAll owner
      <*> Recurring.selectAll owner
      <*> Accounts.selectAll owner
      <*> Accounts.selectTransfers owner
      <*> Archives.selectAll owner
      <*> selectTransactions owner
      <*> Receipts.selectAll owner
      <*> Coupons.selectAll owner

-- | Replaces everything that the owner has.
restore :: Keeping -> Database -> Owner -> Backup -> IO (Either Refusal ())
restore keeping database owner content = changeOrTry keeping database owner $ do
  Database.query (deleteAll owner)
  restoring "categories" (Categories.insertAll owner content.categories)
  restoring "accounts" (Accounts.insertAll owner content.accounts)
  restoring "transfers" (Accounts.insertTransfers owner content.transfers)
  restoring "archives" (Archives.insertAll owner content.archives)
  restoring "receipts" (Receipts.insertAll owner content.receipts)
  restoring "coupons" (Coupons.insertAll owner content.coupons)
  restoring "transactions" (void (Line.insert owner (map lineOf content.transactions)))
  -- Some of its months come from the entries.
  restoring "recurring_entries" (Recurring.insertAll owner content.recurring)
 where
  -- A repeated key is the only thing that the check of the items lets through.
  restoring table action = action `Database.whenUnique` Invalid [table]

-- | Removes everything, in an order that the links accept.
deleteAll :: Owner -> Query ()
deleteAll owner = do
  startJournalOver owner
  forgetDeleted owner
  for_ tables $ \table ->
    Database.execute ("DELETE FROM " <> table <> " WHERE owner_id = $1") (Database.value owner)
 where
  tables =
    [ "receipts"
    , "coupons"
    , "transactions"
    , "archives"
    , "recurring_entries"
    , "categories"
    , "transfers"
    , "accounts"
    ]

-- | Every entry with its links. Both queries see the same data in the same order.
selectTransactions :: Owner -> Query [BackupTransaction]
selectTransactions owner = do
  transactions <- Line.select owner "ORDER BY occurred_on, id" mempty
  links <-
    Database.rows
      """
      SELECT archive_id, recurring_id, recurring_month
      FROM transactions
      WHERE owner_id = $1
      ORDER BY occurred_on, id
      """
      (Database.value owner)
      ((,) <$> Database.optionalColumn <*> (linkOf <$> Database.optionalColumn <*> Database.optionalColumn))
  pure (zipWith together transactions links)
 where
  linkOf identifier month = RecurringLink <$> identifier <*> month
  together transaction (archive, recurring) = BackupTransaction{transaction, archive, recurring}

lineOf :: BackupTransaction -> NewLine
lineOf one =
  NewLine
    { identifier = Just one.transaction.identifier
    , request = Nothing
    , archive = one.archive
    , recurring = one.recurring
    , installment = one.transaction.installment
    , entry = one.transaction.entry
    }
