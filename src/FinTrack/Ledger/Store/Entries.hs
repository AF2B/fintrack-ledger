{-# LANGUAGE MultilineStrings #-}

-- | Keeps the entries.
module FinTrack.Ledger.Store.Entries
  ( -- * Reading
    ofMonth
  , ofMonths
  , ofEveryMonth
  , ofAccounts
  , archived
  , months
  , balanceBefore
  , livingCost
  , categoryUses

    -- * Recording
  , create
  , createBatch
  , recordedBefore

    -- * Changing
  , update
  , setCategory
  , setAccount
  , delete
  , takeBack
  , clear
  , forgetDeleted
  )
where

import Control.Monad (void, when)
import Data.Bits (shiftR)
import Data.List (genericLength)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.UUID.V5 qualified as Uuid
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Builtin (Other), Category (..))
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Line (NewLine (..), days, entryValues, inMonths, line)
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Ledger.Suggestion (CategoryUse (..))
import FinTrack.Money (Cents)
import FinTrack.Service.Database (Database, Query, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Every entry of a month, by day.
ofMonth :: Database -> Owner -> Month -> IO [Transaction]
ofMonth database owner month = ofMonths database owner month month

-- | Every entry of a sequence of months, by day.
ofMonths
  :: Database
  -> Owner
  -> Month
  -> Month
  -- ^ the last month, included
  -> IO [Transaction]
ofMonths database owner from to =
  Database.run database $
    Line.select
      owner
      ("AND occurred_on BETWEEN $2 AND $3 AND " <> inMonths <> " ORDER BY occurred_on, id")
      (days from to)

-- | Every entry of every month, the newest first.
ofEveryMonth :: Database -> Owner -> IO [Transaction]
ofEveryMonth database owner =
  Database.run database $
    Line.select owner ("AND " <> inMonths <> " ORDER BY occurred_on DESC, id") mempty

-- | The entries of some accounts in a sequence of months, by day.
ofAccounts
  :: Database
  -> Owner
  -> [UUID]
  -> (Month, Month)
  -- ^ the first and the last month, both included
  -> IO [Transaction]
ofAccounts database owner accounts (from, to) =
  Database.run database $
    Line.select
      owner
      "AND account_id = ANY($2) AND occurred_on BETWEEN $3 AND $4 ORDER BY occurred_on, id"
      (Database.many accounts <> days from to)

-- | Every archived entry, by day.
archived :: Database -> Owner -> IO [Transaction]
archived database owner =
  Database.run database $
    Line.select owner "AND archive_id IS NOT NULL ORDER BY occurred_on, id" mempty

-- | Every month that has entries, the latest first.
months :: Database -> Owner -> IO [Month]
months database owner =
  Database.run database $
    Database.rows
      -- The cast avoids the time zone that date_trunc gives to a plain date.
      ( """
        SELECT DISTINCT date_trunc('month', occurred_on::timestamp)::date AS month
        FROM transactions
        WHERE owner_id = $1 AND\x20
        """
          <> inMonths
          <> " ORDER BY month DESC"
      )
      (Database.value owner)
      Database.column

-- | What the accounts started with, and what is left of everything recorded before a month
-- and of every imported file.
--
-- The removed accounts count too: their entries stay. An imported entry is in no month,
-- whatever its day is: left out here, it would only count when the month turns.
balanceBefore :: Database -> Owner -> Month -> IO Cents
balanceBefore database owner month =
  Database.run database $
    Database.theRow
      ( """
        SELECT (
          (SELECT coalesce(sum(CASE direction WHEN $3 THEN amount_cents ELSE -amount_cents END), 0)
           FROM transactions
           WHERE owner_id = $1 AND (occurred_on < $2 OR NOT\x20
        """
          <> inMonths
          <> """
             ))
               + (SELECT coalesce(sum(initial_cents), 0) FROM accounts WHERE owner_id = $1)
             )::bigint
             """
      )
      (Database.value owner <> Database.value month <> Database.value Income)
      Database.column

-- | What each month spent besides installments and recurring entries, which tell it
-- themselves.
livingCost
  :: Database
  -> Owner
  -> Month
  -> Month
  -- ^ the last month, included
  -> IO (Map Month Cents)
livingCost database owner from to =
  Map.fromList
    <$> Database.run
      database
      ( Database.rows
          ( """
            SELECT date_trunc('month', occurred_on::timestamp)::date, sum(amount_cents)::bigint
            FROM transactions
            WHERE owner_id = $1 AND occurred_on BETWEEN $2 AND $3 AND direction = $4
              AND plan_id IS NULL AND recurring_id IS NULL AND\x20
            """
              <> inMonths
              <> " GROUP BY 1"
          )
          (Database.value owner <> days from to <> Database.value Expense)
          ((,) <$> Database.column <*> Database.column)
      )

-- | How often the owner gave each category to each description. An entry without a category
-- of its own teaches nothing.
categoryUses :: Database -> Owner -> IO [CategoryUse]
categoryUses database owner =
  Database.run database $
    Database.rows
      """
      SELECT description, direction, category, count(*), max(occurred_on)
      FROM transactions
      WHERE owner_id = $1 AND category <> $2
      GROUP BY description, direction, category
      """
      (Database.value owner <> Database.value (Builtin Other))
      ( CategoryUse
          <$> Database.column
          <*> Database.column
          <*> Database.column
          <*> Database.column
          <*> Database.column
      )

-- | Records an entry. A repeated request gives what the first one recorded.
create
  :: Database
  -> Owner
  -> Maybe UUID
  -- ^ names the request, when the caller can repeat it
  -> Entry
  -> IO (Either Refusal Transaction)
create database owner request entry = change database owner $ do
  recorded <-
    recordedBefore (Line.select owner "AND request_id = $2" . Database.value) request [entry]
  case listToMaybe recorded of
    Just transaction -> pure transaction
    Nothing -> do
      checkPlace owner entry.category entry.account
      checkOpen owner [Calendar.monthOf entry.date]
      identifier <- Database.query (Line.insertOne owner (line entry){request})
      pure
        Transaction
          { identifier
          , entry
          , installment = Nothing
          , isArchived = False
          , hasReceipt = False
          , hasCoupon = False
          }

-- | Records every entry, or none. A repeated request records nothing.
createBatch
  :: Database
  -> Owner
  -> Maybe UUID
  -- ^ names the request, when the caller can repeat it
  -> [Entry]
  -> IO (Either Refusal ())
createBatch database owner request entries = change database owner $ do
  recorded <- recordedBefore selectBatch request entries
  when (null recorded) $ do
    mapM_ (checkCategory owner) (Map.keys (Map.fromList [(entry.category, ()) | entry <- entries]))
    checkAccounts owner (map (.account) entries)
    checkOpen owner (map (Calendar.monthOf . (.date)) entries)
    void (Database.query (Line.insert owner lines'))
 where
  lines' = case request of
    Nothing -> map line entries
    Just key -> [(line entry){request = Just (keyOf key place)} | (place, entry) <- zip [0 ..] entries]
  -- The key after the last one tells whether the first request had more entries.
  selectBatch key =
    Line.select
      owner
      "AND request_id = ANY($2) ORDER BY array_position($2, request_id)"
      (Database.many [keyOf key place | place <- [0 .. genericLength entries]])

-- | Gives each entry of a request a key of its own, always the same.
keyOf :: UUID -> Integer -> UUID
keyOf request place = Uuid.generateNamed request [fromInteger (place `shiftR` bits) | bits <- [56, 48 .. 0]]

-- | What an earlier request with the same name recorded, or nothing when this is the first.
-- It is refused when it asks for something else.
recordedBefore
  :: (UUID -> Query [Transaction])
  -- ^ finds the entries of a request, in order
  -> Maybe UUID
  -- ^ the name of the request
  -> [Entry]
  -- ^ what this one asks for
  -> Write Refusal [Transaction]
recordedBefore find request wanted = do
  recorded <- maybe (pure []) (Database.query . find) request
  when (not (null recorded) && map (.entry) recorded /= wanted) (Database.refuse AlreadySent)
  pure recorded

-- | Replaces the content of an entry.
update :: Database -> Owner -> UUID -> Entry -> IO (Either Refusal ())
update database owner identifier entry = change database owner $ do
  checkPlace owner entry.category entry.account
  checkEditable owner [identifier]
  checkOpen owner [Calendar.monthOf entry.date]
  changesOne $
    Database.execute
      """
      UPDATE transactions
      SET description = $3, category = $4, direction = $5, amount_cents = $6, occurred_on = $7, note = $8,
        account_id = $9
      WHERE owner_id = $1 AND id = $2
      """
      (Database.value owner <> Database.value identifier <> entryValues entry)

-- | Moves entries to a category: all of them, or none.
setCategory
  :: Database
  -> Owner
  -> [UUID]
  -- ^ each one once
  -> Category
  -> IO (Either Refusal ())
setCategory database owner identifiers category = change database owner $ do
  checkCategory owner category
  checkEditable owner identifiers
  changesOne $
    Database.execute
      "UPDATE transactions SET category = $3 WHERE owner_id = $1 AND id = ANY($2)"
      (Database.value owner <> Database.many identifiers <> Database.value category)

-- | Moves entries to an account, or to none: all of them, or none.
setAccount
  :: Database
  -> Owner
  -> [UUID]
  -- ^ each one once
  -> Maybe UUID
  -> IO (Either Refusal ())
setAccount database owner identifiers account = change database owner $ do
  checkAccounts owner [account]
  checkEditable owner identifiers
  changesOne $
    Database.execute
      "UPDATE transactions SET account_id = $3 WHERE owner_id = $1 AND id = ANY($2)"
      (Database.value owner <> Database.many identifiers <> Database.optional account)

-- | Removes entries: all of them, or none. 'takeBack' undoes it while they are recent.
delete
  :: Database
  -> Owner
  -> [UUID]
  -- ^ each one once
  -> IO (Either Refusal ())
delete database owner identifiers = change database owner $ do
  checkEditable owner identifiers
  Database.query (forgetOld owner)
  void . Database.query $
    Database.execute
      ( "WITH gone AS (DELETE FROM transactions WHERE owner_id = $1 AND id = ANY($2) RETURNING *)\n\
        \INSERT INTO deleted_transactions ("
          <> movedColumns
          <> ") SELECT "
          <> movedColumns
          <> " FROM gone"
      )
      (Database.value owner <> Database.many identifiers)

-- | Takes back entries that were deleted a moment ago, with their links: all of them, or
-- none. The place of one may be taken by now.
takeBack
  :: Database
  -> Owner
  -> [UUID]
  -- ^ each one once
  -> IO (Either Refusal ())
takeBack database owner identifiers = change database owner $ do
  Database.query (forgetOld owner)
  deletedDays <-
    Database.query $
      Database.rows
        "SELECT occurred_on FROM deleted_transactions WHERE owner_id = $1 AND id = ANY($2)"
        (Database.value owner <> Database.many identifiers)
        Database.column
  when (length deletedDays /= length identifiers) (Database.refuse NotFound)
  checkOpen owner (map Calendar.monthOf (deletedDays :: [Date]))
  void $
    Database.execute
      ( "WITH back AS (DELETE FROM deleted_transactions WHERE owner_id = $1 AND id = ANY($2) RETURNING *)\n\
        \INSERT INTO transactions ("
          <> movedColumns
          <> ") SELECT "
          <> movedColumns
          <> " FROM back"
      )
      (Database.value owner <> Database.many identifiers)
      `Database.whenUnique` Duplicate

-- | Removes every entry that is not archived. The recurring ones that were among them may be
-- applied, and are expected, again.
clear :: Database -> Owner -> IO (Either Refusal ())
clear database owner = change database owner . Database.query $ do
  forgetDeleted owner
  _ <-
    Database.execute
      "DELETE FROM transactions WHERE owner_id = $1 AND archive_id IS NULL"
      (Database.value owner)
  void $
    -- Only the months that are archived stay.
    Database.execute
      """
      UPDATE recurring_entries AS recurring
      SET last_month = (
          SELECT max(recurring_month) FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id
        ),
        applied_months = ARRAY(
          SELECT recurring_month FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id ORDER BY 1
        )
      WHERE owner_id = $1 AND last_month IS NOT NULL
      """
      (Database.value owner)

-- | Every column of an open entry: none may be lost on the way back.
movedColumns :: Text
movedColumns =
  """
  owner_id, id, request_id, recurring_id, recurring_month,
  plan_id, installment_number, installment_count,
  description, category, direction, amount_cents, occurred_on, note, account_id
  """

-- | Forgets the deleted entries: none can come back.
forgetDeleted :: Owner -> Query ()
forgetDeleted owner =
  void
    (Database.execute "DELETE FROM deleted_transactions WHERE owner_id = $1" (Database.value owner))

-- | Forgets the entries that were deleted long ago.
forgetOld :: Owner -> Query ()
forgetOld owner =
  void $
    Database.execute
      """
      DELETE FROM deleted_transactions
      WHERE owner_id = $1 AND deleted_at < now() - interval '10 minutes'
      """
      (Database.value owner)
