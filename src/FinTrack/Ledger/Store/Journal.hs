{-# LANGUAGE MultilineStrings #-}

-- | Reads what the database kept about each change of the entries, and undoes it.
module FinTrack.Ledger.Store.Journal
  ( knownSince
  , instants
  , Instants (..)
  , actions
  , undo
  )
where

import Control.Monad (unless, when)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Entry (Entry, Transaction (..))
import FinTrack.Ledger.Journal
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Line (days, entryRow, inMonths, openColumns, transactionRow)
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Service.Database (Database, Parameters, Query)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | From when on the changes of a person are known.
knownSince :: Database -> Owner -> IO UTCTime
knownSince database owner =
  Database.run database $
    Database.theRow
      """
      SELECT greatest(
        now() - interval '1 year',
        (SELECT known_since FROM entry_journals WHERE owner_id = $1)
      )
      """
      (Database.value owner)
      Database.column

-- | What tells how a month was at two instants.
data Instants = Instants
  { current :: [Transaction]
  -- ^ the entries of the month now, and the ones that changed since the first instant
  , first :: Past
  , second :: Past
  }

-- | Reads what tells how a month was at two instants, all of it at the same moment.
instants
  :: Database
  -> Owner
  -> Month
  -> UTCTime
  -> Maybe UTCTime
  -- ^ the second instant, or now
  -> IO Instants
instants database owner month from to = Database.run database $ do
  first <- pastSince owner from
  second <- maybe (pure Past{existing = [], absent = []}) (pastSince owner) to
  let touched = map (.identifier) first.existing <> first.absent
  current <-
    Line.select
      owner
      ("AND (occurred_on BETWEEN $2 AND $3 OR id = ANY($4)) AND " <> inMonths)
      (days month month <> Database.many touched)
  pure Instants{current, first, second}

-- | The first change of each entry after an instant tells how it was then.
pastSince :: Owner -> UTCTime -> Query Past
pastSince owner instant =
  Past
    <$> Database.rows
      ( "SELECT past.id, "
          <> entryColumns
          <> """
             , past.plan_id, past.installment_number::bigint, past.installment_count::bigint, false, false, false
             FROM (
             """
          <> firstChanges
          <> """
             ) AS change
             CROSS JOIN LATERAL jsonb_populate_record(NULL::transactions, change.before) AS past
             WHERE change.before IS NOT NULL
             """
      )
      parameters
      transactionRow
    <*> Database.rows
      ("SELECT transaction_id FROM (" <> firstChanges <> ") AS change WHERE before IS NULL")
      parameters
      Database.column
 where
  parameters = Database.value owner <> Database.value instant
  firstChanges =
    """
    SELECT DISTINCT ON (transaction_id) transaction_id, before
    FROM entry_changes
    WHERE owner_id = $1 AND changed_at >= $2
    ORDER BY transaction_id, sequence
    """

-- | The columns of 'entryRow' in a line called @past@.
entryColumns :: Text
entryColumns =
  """
  past.description, past.category, past.direction, past.amount_cents, past.occurred_on, past.note, past.account_id
  """

-- | The latest actions, from the newest.
actions
  :: Database
  -> Owner
  -> Maybe Int
  -- ^ only the ones before this place
  -> Int
  -- ^ how many, at most
  -> IO [Action]
actions database owner before limit = Database.run database $ do
  examples <- exampleEntries parameters
  Database.rows
    ( touchedEntries
        <> """
           SELECT action_id, place, min(changed_at),
             count(*) FILTER (WHERE before IS NULL),
             count(*) FILTER (WHERE before IS NOT NULL AND after IS NOT NULL),
             count(*) FILTER (WHERE after IS NULL),
             NOT bool_or(is_old)
           FROM touched
           GROUP BY action_id, place
           ORDER BY place DESC
           """
    )
    parameters
    ( withExamples examples
        <$> Database.column
        <*> Database.column
        <*> Database.column
        <*> Database.column
        <*> Database.column
        <*> Database.column
        <*> Database.column
    )
 where
  parameters = Database.value owner <> Database.optional before <> Database.value limit
  withExamples examples identifier place at created changed removed isLast =
    Action{identifier, place, at, created, changed, removed, isLast, examples = differences}
   where
    differences =
      [ Difference{identifier = entry, before = Map.lookup True sides, after = Map.lookup False sides}
      | (entry, sides) <- Map.toList (Map.findWithDefault Map.empty identifier examples)
      ]

-- | Some entries of each action of a page, before (true) and after it.
exampleEntries :: Parameters -> Query (Map UUID (Map UUID (Map Bool Entry)))
exampleEntries parameters =
  foldr put Map.empty
    <$> Database.rows
      ( touchedEntries
          <> """
             SELECT touched.action_id, touched.transaction_id, side.is_before,
             """
          <> entryColumns
          <> " "
          <> """
             FROM touched
             CROSS JOIN LATERAL (VALUES (true, touched.before), (false, touched.after)) AS side (is_before, content)
             CROSS JOIN LATERAL jsonb_populate_record(NULL::transactions, side.content) AS past
             WHERE touched.position <= 5 AND side.content IS NOT NULL
             """
      )
      parameters
      ((,,,) <$> Database.column <*> Database.column <*> Database.column <*> entryRow)
 where
  put (action, one, isBefore, entry) =
    Map.insertWith (Map.unionWith Map.union) action (Map.singleton one (Map.singleton isBefore entry))

-- | Every entry of the actions of a page, before and after each one. What came after is
-- what the next change found, or the entry of now.
touchedEntries :: Text
touchedEntries =
  """
  WITH page AS (
    SELECT action_id, min(sequence) AS place
    FROM entry_changes
    WHERE owner_id = $1
    GROUP BY action_id
    HAVING $2::bigint IS NULL OR min(sequence) < $2
    ORDER BY place DESC
    LIMIT $3
  ), touched AS (
    SELECT page.action_id, page.place, change.transaction_id, change.changed_at, change.before,
      later.sequence IS NOT NULL AS is_old,
      CASE
        WHEN later.sequence IS NOT NULL THEN later.before
        WHEN line.id IS NOT NULL THEN to_jsonb(line)
      END AS after,
      row_number() OVER (PARTITION BY page.action_id ORDER BY change.sequence) AS position
    FROM page
    JOIN entry_changes AS change ON change.owner_id = $1 AND change.action_id = page.action_id
    LEFT JOIN LATERAL (
      SELECT sequence, before
      FROM entry_changes
      WHERE owner_id = $1 AND transaction_id = change.transaction_id AND sequence > change.sequence
      ORDER BY sequence
      LIMIT 1
    ) AS later ON true
    LEFT JOIN transactions AS line ON line.owner_id = $1 AND line.id = change.transaction_id
  )\x20
  """

-- | Puts the entries of an action back as they were before it. It is one more action, so it
-- can be undone too. It is refused when another one touched the same entries since then:
-- that one would be lost.
undo :: Database -> Owner -> UUID -> IO (Either Refusal ())
undo database owner action = change database owner $ do
  (count, isOld) <-
    Database.query $
      Database.theRow
        """
        SELECT count(*), coalesce(bool_or(EXISTS (
          SELECT FROM entry_changes AS later
          WHERE later.owner_id = $1 AND later.transaction_id = change.transaction_id
            AND later.sequence > change.sequence
        )), false)
        FROM entry_changes AS change
        WHERE owner_id = $1 AND action_id = $2
        """
        parameters
        ((,) <$> Database.column <*> Database.column)
  when ((count :: Int) == 0) (Database.refuse NotFound)
  when isOld (Database.refuse ChangedSince)
  places <- Database.query (Database.rows placesStatement parameters Database.column)
  checkOpen owner (map Calendar.monthOf (places :: [Date]))
  mapM_ run [expectAgain, removeCreated, putBackChanged]
  returned <- run putBackRemoved
  unless (returned == 0) $ mapM_ run [forgetDeletion, markApplied]
 where
  parameters = Database.value owner <> Database.value action
  run statement = Database.execute statement parameters `Database.whenUnique` Duplicate

-- | The days of the entries of an action, before it and now.
placesStatement :: Text
placesStatement =
  """
  SELECT (before ->> 'occurred_on')::date FROM entry_changes
  WHERE owner_id = $1 AND action_id = $2 AND before IS NOT NULL
  UNION
  SELECT occurred_on FROM transactions
  WHERE owner_id = $1 AND id IN (SELECT transaction_id FROM entry_changes WHERE owner_id = $1 AND action_id = $2)
  """

-- | A month that received a recurring entry by this action expects it again. An entry that
-- was there before, and that an action only brought back, changes nothing.
expectAgain :: Text
expectAgain =
  """
  UPDATE recurring_entries AS recurring
  SET applied_months = kept.months, last_month = (SELECT max(month) FROM unnest(kept.months) AS month)
  FROM (
    SELECT known.id, ARRAY(
      SELECT unnest(known.applied_months)
      EXCEPT
      SELECT line.recurring_month
      FROM transactions AS line
      JOIN entry_changes AS change ON change.owner_id = $1 AND change.transaction_id = line.id
      WHERE line.owner_id = $1 AND line.recurring_id = known.id
        AND change.action_id = $2 AND change.before IS NULL
        AND NOT EXISTS (
          SELECT FROM entry_changes AS earlier
          WHERE earlier.owner_id = $1 AND earlier.transaction_id = line.id AND earlier.sequence < change.sequence
        )
      ORDER BY 1
    ) AS months
    FROM recurring_entries AS known
    WHERE known.owner_id = $1
  ) AS kept
  WHERE recurring.owner_id = $1 AND recurring.id = kept.id AND recurring.applied_months <> kept.months
  """

removeCreated :: Text
removeCreated =
  """
  DELETE FROM transactions
  WHERE owner_id = $1 AND id IN (
    SELECT transaction_id FROM entry_changes WHERE owner_id = $1 AND action_id = $2 AND before IS NULL
  )
  """

-- | The links to a request or to a recurring entry are not a part of any change: an entry
-- keeps the ones that it has now.
putBackChanged :: Text
putBackChanged =
  """
  UPDATE transactions
  SET description = past.description, category = past.category, direction = past.direction,
    amount_cents = past.amount_cents, occurred_on = past.occurred_on, note = past.note,
    account_id = past.account_id, plan_id = past.plan_id,
    installment_number = past.installment_number, installment_count = past.installment_count
  FROM entry_changes AS change
  CROSS JOIN LATERAL jsonb_populate_record(NULL::transactions, change.before) AS past
  WHERE change.owner_id = $1 AND change.action_id = $2 AND change.before IS NOT NULL
    AND transactions.owner_id = $1 AND transactions.id = change.transaction_id
  """

putBackRemoved :: Text
putBackRemoved =
  "INSERT INTO transactions ("
    <> openColumns
    <> ") SELECT "
    <> openColumns
    <> " "
    <> """
       FROM (
         SELECT past.*
         FROM entry_changes AS change
         CROSS JOIN LATERAL jsonb_populate_record(NULL::transactions, change.before) AS past
         WHERE change.owner_id = $1 AND change.action_id = $2 AND change.before IS NOT NULL
           AND NOT EXISTS (SELECT FROM transactions WHERE owner_id = $1 AND id = change.transaction_id)
       ) AS past
       """

-- | What came back is no longer deleted.
forgetDeletion :: Text
forgetDeletion =
  """
  DELETE FROM deleted_transactions
  WHERE owner_id = $1 AND id IN (
    SELECT transaction_id FROM entry_changes WHERE owner_id = $1 AND action_id = $2
  )
  """

-- | A recurring entry that came back is in its month.
markApplied :: Text
markApplied =
  """
  UPDATE recurring_entries AS recurring
  SET applied_months = ARRAY(SELECT unnest(recurring.applied_months) UNION SELECT unnest(back.months) ORDER BY 1),
    last_month = greatest(recurring.last_month, (SELECT max(month) FROM unnest(back.months) AS month))
  FROM (
    SELECT line.recurring_id, array_agg(line.recurring_month) AS months
    FROM transactions AS line
    JOIN entry_changes AS change ON change.owner_id = $1 AND change.transaction_id = line.id
    WHERE line.owner_id = $1 AND line.recurring_id IS NOT NULL
      AND change.action_id = $2 AND change.before IS NOT NULL
    GROUP BY line.recurring_id
  ) AS back
  WHERE recurring.owner_id = $1 AND recurring.id = back.recurring_id
  """
