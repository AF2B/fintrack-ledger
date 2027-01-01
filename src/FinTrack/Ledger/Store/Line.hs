{-# LANGUAGE MultilineStrings #-}

-- | How an entry becomes a line of the table, and a line becomes an entry.
module FinTrack.Ledger.Store.Line
  ( -- * Reading
    select
  , transactionRow
  , entryRow
  , inMonths
  , days

    -- * Writing
  , NewLine (..)
  , line
  , insert
  , insertOne
  , entryValues
  , openColumns
  )
where

import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Backup (RecurringLink (..))
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..))
import FinTrack.Service.Database (Parameters, Query, Row)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Reads the entries of an owner.
select
  :: Owner
  -- ^ becomes @$1@
  -> Text
  -- ^ what comes after @WHERE owner_id = $1@, with the order
  -> Parameters
  -- ^ the values from @$2@ on
  -> Query [Transaction]
select owner condition parameters =
  Database.rows
    -- Looking for the receipts and the coupons of the owner alone matters: with EXISTS,
    -- PostgreSQL reads those of every person.
    ( """
      SELECT id, description, category, direction, amount_cents, occurred_on, note, account_id,
        plan_id, installment_number::bigint, installment_count::bigint, archive_id IS NOT NULL,
        id IN (SELECT transaction_id FROM receipts WHERE owner_id = $1),
        id IN (SELECT transaction_id FROM coupons WHERE owner_id = $1)
      FROM transactions
      WHERE owner_id = $1\x20
      """
        <> condition
    )
    (Database.value owner <> parameters)
    transactionRow

-- | The columns that 'select' reads.
transactionRow :: Row Transaction
transactionRow =
  Transaction
    <$> Database.column
    <*> entryRow
    <*> installmentRow
    <*> Database.column
    <*> Database.column
    <*> Database.column

-- | The columns from the description to the account.
entryRow :: Row Entry
entryRow =
  Entry
    <$> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.column
    <*> Database.optionalColumn

installmentRow :: Row (Maybe Installment)
installmentRow = place <$> Database.optionalColumn <*> Database.optionalColumn <*> Database.optionalColumn
 where
  place plan number count = Installment <$> plan <*> number <*> count

-- | The condition that leaves out the entries of imported files: they are history only.
inMonths :: Text
inMonths =
  """
  (archive_id IS NULL OR archive_id IN (
    SELECT id FROM archives WHERE owner_id = $1 AND month IS NOT NULL
  ))
  """

-- | The first and the last day of a sequence of months, for @BETWEEN@.
days :: Month -> Month -> Parameters
days from to = Database.value (Calendar.dayIn from 1) <> Database.value (Calendar.dayIn to 31)

-- | An entry to record, with every link that it may have.
data NewLine = NewLine
  { identifier :: Maybe UUID
  -- ^ a new one when it is absent
  , request :: Maybe UUID
  -- ^ names the request that records it
  , archive :: Maybe UUID
  , recurring :: Maybe RecurringLink
  , installment :: Maybe Installment
  , entry :: Entry
  }

-- | An entry without any link.
line :: Entry -> NewLine
line entry =
  NewLine
    { identifier = Nothing
    , request = Nothing
    , archive = Nothing
    , recurring = Nothing
    , installment = Nothing
    , entry
    }

-- | Records entries, in order, in a single statement.
insert :: Owner -> [NewLine] -> Query Int
insert owner entries = Database.execute insertStatement (lineValues owner entries)

-- | Records one entry and gives its identifier.
insertOne :: Owner -> NewLine -> Query UUID
insertOne owner entry = Database.theRow (insertStatement <> " RETURNING id") (lineValues owner [entry]) Database.column

insertStatement :: Text
insertStatement =
  """
  INSERT INTO transactions (
    owner_id, id, request_id, archive_id, recurring_id, recurring_month,
    plan_id, installment_number, installment_count,
    description, category, direction, amount_cents, occurred_on, note, account_id
  )
  SELECT $1, coalesce(id, uuidv7()), request_id, archive_id, recurring_id, recurring_month,
    plan_id, installment_number, installment_count,
    description, category, direction, amount_cents, occurred_on, note, account_id
  FROM unnest(
    $2::uuid[], $3::uuid[], $4::uuid[], $5::uuid[], $6::date[], $7::uuid[], $8::bigint[], $9::bigint[],
    $10::text[], $11::text[], $12::text[], $13::bigint[], $14::date[], $15::text[], $16::uuid[]
  ) AS line (
    id, request_id, archive_id, recurring_id, recurring_month, plan_id, installment_number, installment_count,
    description, category, direction, amount_cents, occurred_on, note, account_id
  )
  """

lineValues :: Owner -> [NewLine] -> Parameters
lineValues owner entries =
  Database.value owner
    <> Database.columns (.identifier) entries
    <> Database.columns (.request) entries
    <> Database.columns (.archive) entries
    <> Database.columns (fmap (.identifier) . (.recurring)) entries
    <> Database.columns (fmap (.month) . (.recurring)) entries
    <> Database.columns (fmap (.plan) . (.installment)) entries
    <> Database.columns (fmap (.number) . (.installment)) entries
    <> Database.columns (fmap (.count) . (.installment)) entries
    <> Database.many (map (.entry.description) entries)
    <> Database.many (map (.entry.category) entries)
    <> Database.many (map (.entry.direction) entries)
    <> Database.many (map (.entry.amount) entries)
    <> Database.many (map (.entry.date) entries)
    <> Database.many (map (.entry.note) entries)
    <> Database.columns (.entry.account) entries

-- | The values of one entry, from the description to the account.
entryValues :: Entry -> Parameters
entryValues entry =
  Database.value entry.description
    <> Database.value entry.category
    <> Database.value entry.direction
    <> Database.value entry.amount
    <> Database.value entry.date
    <> Database.value entry.note
    <> Database.optional entry.account

-- | Every column of an open entry: none may be lost on the way back.
openColumns :: Text
openColumns =
  """
  owner_id, id, request_id, recurring_id, recurring_month,
  plan_id, installment_number, installment_count,
  description, category, direction, amount_cents, occurred_on, note, account_id
  """
