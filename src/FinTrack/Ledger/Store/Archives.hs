{-# LANGUAGE MultilineStrings #-}

-- | Keeps the closed months and the imported files.
module FinTrack.Ledger.Store.Archives
  ( archives
  , totals

    -- * Months
  , closeMonth
  , reopenMonth

    -- * Files
  , importFiles
  , deleteImport
  , clear

    -- * Backup
  , selectAll
  , insertAll
  )
where

import Control.Monad (void, when)
import Data.Foldable (for_)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Ledger.Archive
  ( Archive (..)
  , ArchivedTotal (..)
  , ImportedFile (..)
  , Origin (..)
  , closingName
  , originCode
  , parseOrigin
  )
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Line (days, line)
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Service.Database (Database, Query, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Every archive, by name.
archives :: Database -> Owner -> IO [Archive]
archives database = Database.run database . selectAll

-- | What the archived entries add up to.
totals :: Database -> Owner -> IO [ArchivedTotal]
totals database owner =
  Database.run database $
    Database.rows
      """
      SELECT archive_id, date_trunc('month', occurred_on::timestamp)::date, category, direction,
        sum(amount_cents)::bigint, count(*)
      FROM transactions
      WHERE owner_id = $1 AND archive_id IS NOT NULL
      GROUP BY 1, 2, 3, 4
      """
      (Database.value owner)
      ( ArchivedTotal
          <$> Database.column
          <*> Database.column
          <*> Database.column
          <*> Database.column
          <*> Database.column
          <*> Database.column
      )

-- | Archives every entry of a month, which then never changes. An imported file may already
-- have the name of the archive.
closeMonth
  :: Database
  -> Owner
  -> Month
  -> Date
  -- ^ today
  -> IO (Either Refusal ())
closeMonth database owner month today = change database owner $ do
  checkOpen owner [month]
  archive <- insertArchive owner (closingName month) Closing (Just month) today
  closed <-
    Database.query $
      Database.execute
        """
        UPDATE transactions
        SET archive_id = $2
        WHERE owner_id = $1 AND archive_id IS NULL AND occurred_on BETWEEN $3 AND $4
        """
        (Database.value owner <> Database.value archive <> days month month)
  when (closed == 0) (Database.refuse MonthEmpty)

-- | Makes the entries of a closed month editable again.
reopenMonth :: Database -> Owner -> Month -> IO (Either Refusal ())
reopenMonth database owner month = change database owner $ do
  found <-
    Database.query $
      Database.firstRow
        "SELECT id FROM archives WHERE owner_id = $1 AND month = $2"
        (Database.value owner <> Database.value month)
        Database.column
  archive <- maybe (Database.refuse NotFound) pure found
  Database.query $ do
    _ <-
      Database.execute
        "UPDATE transactions SET archive_id = NULL WHERE owner_id = $1 AND archive_id = $2"
        (Database.value owner <> Database.value (archive :: UUID))
    deleteArchive owner archive

-- | Archives every file, or none. A file replaces the import that has the same name, and a
-- closed month may already have it.
importFiles
  :: Database
  -> Owner
  -> [ImportedFile]
  -> Date
  -- ^ today
  -> IO (Either Refusal ())
importFiles database owner files today = change database owner . for_ files $ \file -> do
  previous <-
    Database.query $
      Database.rows
        "SELECT id FROM archives WHERE owner_id = $1 AND name = $2 AND origin = $3"
        (Database.value owner <> Database.value file.name <> Database.value (originCode Import))
        Database.column
  Database.query (for_ previous (deleteWithEntries owner))
  archive <- insertArchive owner file.name Import Nothing today
  Database.query
    (Line.insert owner [(line entry){Line.archive = Just archive} | entry <- file.entries])

-- | Removes an imported file with its entries. A closed month can only be reopened.
deleteImport :: Database -> Owner -> UUID -> IO (Either Refusal ())
deleteImport database owner archive = change database owner $ do
  origin <-
    Database.query $
      Database.firstRow
        "SELECT origin FROM archives WHERE owner_id = $1 AND id = $2"
        (Database.value owner <> Database.value archive)
        (Database.parsedColumn "an unknown origin" parseOrigin)
  case origin of
    Nothing -> Database.refuse NotFound
    Just Closing -> Database.refuse MonthClosed
    Just Import -> Database.query (deleteWithEntries owner archive)

-- | Removes every archive with its entries, and the memory of every change.
clear :: Database -> Owner -> IO (Either Refusal ())
clear database owner = change database owner . Database.query $ do
  startJournalOver owner
  _ <-
    Database.execute
      "DELETE FROM transactions WHERE owner_id = $1 AND archive_id IS NOT NULL"
      (Database.value owner)
  void (Database.execute "DELETE FROM archives WHERE owner_id = $1" (Database.value owner))

insertArchive
  :: Owner
  -> Text
  -> Origin
  -> Maybe Month
  -> Date
  -> Write Refusal UUID
insertArchive owner name origin month today =
  Database.theRow
    "INSERT INTO archives (owner_id, name, origin, month, registered_on) VALUES ($1, $2, $3, $4, $5) RETURNING id"
    ( Database.value owner
        <> Database.value name
        <> Database.value (originCode origin)
        <> Database.optional month
        <> Database.value today
    )
    Database.column
    `Database.whenUnique` Duplicate

deleteWithEntries :: Owner -> UUID -> Query ()
deleteWithEntries owner archive = do
  _ <-
    Database.execute
      "DELETE FROM transactions WHERE owner_id = $1 AND archive_id = $2"
      (Database.value owner <> Database.value archive)
  deleteArchive owner archive

deleteArchive :: Owner -> UUID -> Query ()
deleteArchive owner archive =
  void $
    Database.execute
      "DELETE FROM archives WHERE owner_id = $1 AND id = $2"
      (Database.value owner <> Database.value archive)

-- | Every archive, by name.
selectAll :: Owner -> Query [Archive]
selectAll owner =
  Database.rows
    "SELECT id, name, origin, month, registered_on FROM archives WHERE owner_id = $1 ORDER BY name"
    (Database.value owner)
    ( Archive
        <$> Database.column
        <*> Database.column
        <*> Database.parsedColumn "an unknown origin" parseOrigin
        <*> Database.optionalColumn
        <*> Database.column
    )

-- | Records archives as they are.
insertAll :: Owner -> [Archive] -> Query ()
insertAll owner items =
  void $
    Database.execute
      """
      INSERT INTO archives (owner_id, id, name, origin, month, registered_on)
      SELECT $1, * FROM unnest($2::uuid[], $3::text[], $4::text[], $5::date[], $6::date[])
      """
      ( Database.value owner
          <> Database.many (map (.identifier) items)
          <> Database.many (map (.name) items)
          <> Database.many (map (originCode . (.origin)) items)
          <> Database.columns (.month) items
          <> Database.many (map (.registeredOn) items)
      )
