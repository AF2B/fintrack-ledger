{-# LANGUAGE MultilineStrings #-}

-- | Keeps the entries that repeat every month.
module FinTrack.Ledger.Store.Recurring
  ( recurring
  , create
  , update
  , delete
  , apply

    -- * Backup
  , selectAll
  , insertAll
  )
where

import Control.Monad (void, when)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import FinTrack.Calendar (Month)
import FinTrack.Ledger.Recurring (Details (..), Recurring (..), entryIn, hasStarted)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Line (entryValues)
import FinTrack.Service.Database (Database, Parameters, Query, Row, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Every recurring entry, by day and description.
recurring :: Database -> Owner -> IO [Recurring]
recurring database = Database.run database . selectAll

-- | Records a recurring entry. It is refused when an equal one exists, or when its source
-- already repeats.
create
  :: Database
  -> Owner
  -> Details
  -> Maybe UUID
  -- ^ the entry that the person decided to repeat, which stays as the one of its month
  -> IO (Either Refusal Recurring)
create database owner details source = change database owner $ do
  checkPlace owner details.category details.account
  checkUnique owner Nothing details
  identifier <-
    Database.query $
      Database.theRow
        """
        INSERT INTO recurring_entries (owner_id, description, category, direction, amount_cents, day, note, account_id)
        VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
        RETURNING id
        """
        (Database.value owner <> detailsValues details)
        Database.column
  month <- traverse (repeatSource owner identifier) source
  pure Recurring{identifier, details, lastMonth = month, applied = maybe [] pure month, first = month}

-- | Makes an entry the one that the recurring one has in its month, and gives that month.
repeatSource
  :: Owner
  -> UUID
  -- ^ the recurring entry
  -> UUID
  -- ^ the entry to repeat
  -> Write Refusal Month
repeatSource owner identifier source = do
  -- What is history changes nothing, not even in a month that is still open.
  checkEditable owner [source]
  -- The identifier of a deleted recurring entry stays in the entries that it created.
  (month, isRepeated) <-
    Database.query $
      Database.theRow
        """
        SELECT occurred_on, EXISTS (
          SELECT 1 FROM recurring_entries WHERE owner_id = $1 AND id = transactions.recurring_id
        )
        FROM transactions
        WHERE owner_id = $1 AND id = $2
        """
        (Database.value owner <> Database.value source)
        ((,) <$> Database.column <*> Database.column)
  when isRepeated (Database.refuse Duplicate)
  Database.query $ do
    _ <-
      Database.execute
        "UPDATE transactions SET recurring_id = $3, recurring_month = $4 WHERE owner_id = $1 AND id = $2"
        (Database.value owner <> Database.value source <> Database.value identifier <> Database.value month)
    _ <-
      Database.execute
        "UPDATE recurring_entries SET first_month = $3 WHERE owner_id = $1 AND id = $2"
        (Database.value owner <> Database.value identifier <> Database.value month)
    markApplied owner identifier month
  pure month

-- | Replaces the content of a recurring entry. What it already created stays as it is.
update :: Database -> Owner -> UUID -> Details -> IO (Either Refusal ())
update database owner identifier details = change database owner $ do
  checkPlace owner details.category details.account
  changesOne $
    Database.execute
      """
      UPDATE recurring_entries
      SET description = $3, category = $4, direction = $5, amount_cents = $6, day = $7, note = $8,
        account_id = $9
      WHERE owner_id = $1 AND id = $2
      """
      (Database.value owner <> Database.value identifier <> detailsValues details)
  checkUnique owner (Just identifier) details

-- | Removes a recurring entry. What it already created stays.
delete :: Database -> Owner -> UUID -> IO (Either Refusal ())
delete database owner identifier =
  change database owner . changesOne $
    Database.execute
      "DELETE FROM recurring_entries WHERE owner_id = $1 AND id = $2"
      (Database.value owner <> Database.value identifier)

-- | Creates the entries of a month, and tells how many. Applying twice creates nothing.
apply
  :: Database
  -> Owner
  -> Month
  -> Maybe UUID
  -- ^ the only one to apply, whatever the month. Without it, all that already started.
  -> IO (Either Refusal Int)
apply database owner month only = change database owner $ do
  checkOpen owner [month]
  known <- Database.query (selectAll owner)
  chosen <- case only of
    Nothing -> pure (filter (hasStarted month) known)
    Just identifier ->
      maybe (Database.refuse NotFound) (pure . pure) (find ((== identifier) . (.identifier)) known)
  Database.query (sum <$> traverse (applyOne owner month) chosen)

-- | Creates the entry of a month, unless the person typed it by hand. The entries of an
-- imported file do not count: they are not in the month. The accounts compare as in
-- 'FinTrack.Ledger.Entry.mayBeSameAccount'.
applyOne :: Owner -> Month -> Recurring -> Query Int
applyOne owner month one = do
  created <-
    Database.execute
      """
      INSERT INTO transactions (
        owner_id, recurring_id, recurring_month,
        description, category, direction, amount_cents, occurred_on, note, account_id
      )
      SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10
      WHERE NOT EXISTS (
        SELECT 1 FROM transactions
        WHERE owner_id = $1 AND description = $4 AND category = $5 AND direction = $6
          AND amount_cents = $7 AND occurred_on = $8 AND archive_id IS NULL
          AND (account_id IS NULL OR $10::uuid IS NULL OR account_id = $10)
      )
      ON CONFLICT (owner_id, recurring_id, recurring_month) WHERE recurring_id IS NOT NULL DO NOTHING
      """
      ( Database.value owner
          <> Database.value one.identifier
          <> Database.value month
          <> entryValues (entryIn month one.details)
      )
  created <$ markApplied owner one.identifier month

markApplied :: Owner -> UUID -> Month -> Query ()
markApplied owner identifier month =
  void $
    Database.execute
      """
      UPDATE recurring_entries
      SET last_month = greatest(last_month, $3),
        applied_months = ARRAY(SELECT unnest(applied_months) UNION SELECT $3 ORDER BY 1)
      WHERE owner_id = $1 AND id = $2
      """
      (Database.value owner <> Database.value identifier <> Database.value month)

-- | Refuses an entry equal to another one, which a month would only receive once.
checkUnique
  :: Owner
  -> Maybe UUID
  -- ^ the entry itself, which does not count
  -> Details
  -> Write Refusal ()
checkUnique owner itself details = do
  exists <-
    Database.query $
      Database.theRow
        """
        SELECT EXISTS (
          SELECT 1 FROM recurring_entries
          WHERE owner_id = $1 AND id <> $2 AND description = $3 AND category = $4 AND direction = $5
            AND amount_cents = $6 AND day = $7 AND (account_id IS NULL OR $8::uuid IS NULL OR account_id = $8)
        )
        """
        ( Database.value owner
            <> Database.value (fromMaybe Uuid.nil itself)
            <> Database.value details.description
            <> Database.value details.category
            <> Database.value details.direction
            <> Database.value details.amount
            <> Database.value details.day
            <> Database.optional details.account
        )
        Database.column
  when exists (Database.refuse Duplicate)

-- | Every recurring entry, by day and description.
selectAll :: Owner -> Query [Recurring]
selectAll owner =
  Database.rows
    """
    SELECT id, description, category, direction, amount_cents, note, account_id, day::bigint, last_month,
      applied_months, first_month
    FROM recurring_entries
    WHERE owner_id = $1
    ORDER BY day, description, id
    """
    (Database.value owner)
    recurringRow

-- | Records recurring entries as they are, after the entries that they created.
insertAll :: Owner -> [Recurring] -> Query ()
insertAll owner items = do
  _ <-
    Database.execute
      """
      INSERT INTO recurring_entries (
        owner_id, id, last_month, first_month, applied_months,
        description, category, direction, amount_cents, day, note, account_id
      )
      SELECT $1, id, last_month, first_month,
        ARRAY(SELECT month FROM unnest($13::bigint[], $14::date[]) AS applied (item, month) WHERE item = place),
        description, category, direction, amount_cents, day, note, account_id
      FROM unnest(
        $2::uuid[], $3::date[], $4::date[],
        $5::text[], $6::text[], $7::text[], $8::bigint[], $9::bigint[], $10::text[], $11::uuid[], $12::bigint[]
      ) AS item (
        id, last_month, first_month,
        description, category, direction, amount_cents, day, note, account_id, place
      )
      """
      ( Database.value owner
          <> Database.many (map (.identifier) items)
          <> Database.columns (.lastMonth) items
          <> Database.columns (.first) items
          <> Database.many (map (.details.description) items)
          <> Database.many (map (.details.category) items)
          <> Database.many (map (.details.direction) items)
          <> Database.many (map (.details.amount) items)
          <> Database.many (map (.details.day) items)
          <> Database.many (map (.details.note) items)
          <> Database.columns (.details.account) items
          <> Database.many (map fst places)
          <> Database.many [place | (place, one) <- places, _ <- one.applied]
          <> Database.many (concatMap (.applied) items)
      )
  completeApplied owner
 where
  -- An array of arrays must have all of them with the same length.
  places = zip [1 :: Int ..] items

-- | Finds the months that an older backup does not tell.
completeApplied :: Owner -> Query ()
completeApplied owner =
  void $
    Database.execute
      """
      UPDATE recurring_entries AS recurring
      SET applied_months = ARRAY(
        SELECT recurring.last_month
        UNION
        SELECT recurring_month FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id
        ORDER BY 1
      )
      WHERE owner_id = $1 AND last_month IS NOT NULL AND applied_months = '{}'
      """
      (Database.value owner)

recurringRow :: Row Recurring
recurringRow =
  Recurring
    <$> Database.column
    <*> detailsRow
    <*> Database.optionalColumn
    <*> Database.manyColumn
    <*> Database.optionalColumn

detailsRow :: Row Details
detailsRow =
  Details
    <$> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.optionalColumn
    <*> Database.column

detailsValues :: Details -> Parameters
detailsValues details =
  Database.value details.description
    <> Database.value details.category
    <> Database.value details.direction
    <> Database.value details.amount
    <> Database.value details.day
    <> Database.value details.note
    <> Database.optional details.account
