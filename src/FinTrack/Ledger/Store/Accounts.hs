{-# LANGUAGE MultilineStrings #-}

-- | Keeps the accounts and the transfers between them.
module FinTrack.Ledger.Store.Accounts
  ( -- * Accounts
    accounts
  , create
  , update
  , remove

    -- * Transfers
  , latestTransfers
  , transfersBetween
  , createTransfer
  , updateTransfer
  , deleteTransfer

    -- * Backup
  , selectAll
  , insertAll
  , selectTransfers
  , insertTransfers
  )
where

import Control.Monad (unless, void)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction (Income))
import FinTrack.Ledger.Account
  ( Account (..)
  , AccountBalance (..)
  , Details (..)
  , Transfer (..)
  , TransferDetails (..)
  )
import FinTrack.Ledger.Card (Card (..), Position (..))
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Service.Database (Database, Parameters, Query, Row, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Every account with its balance, by name, the removed ones included.
accounts
  :: Database
  -> Owner
  -> Date
  -- ^ the last day that the balances count: a person compares them with what the bank shows
  -- today. A later transfer is scheduled.
  -> IO [AccountBalance]
accounts database owner today =
  Database.run database $
    Database.rows
      ( "SELECT "
          <> accountColumns
          <> """
             , (initial_cents
                 + (SELECT coalesce(sum(CASE direction WHEN $3 THEN amount_cents ELSE -amount_cents END), 0)
                    FROM transactions
                    WHERE owner_id = $1 AND account_id = accounts.id AND occurred_on <= $2)
                 + (SELECT coalesce(sum(CASE to_account_id WHEN accounts.id THEN amount_cents ELSE -amount_cents END), 0)
                    FROM transfers
                    WHERE owner_id = $1 AND accounts.id IN (from_account_id, to_account_id) AND occurred_on <= $2)
               )::bigint,
               (SELECT coalesce(sum(amount_cents), 0)
                FROM transfers
                WHERE owner_id = $1 AND to_account_id = accounts.id AND occurred_on > $2)::bigint
             FROM accounts
             WHERE owner_id = $1
             ORDER BY lower(name), id
             """
      )
      (Database.value owner <> Database.value today <> Database.value Income)
      (AccountBalance <$> accountRow <*> (Position <$> Database.column <*> Database.column))

-- | Records an account.
create :: Database -> Owner -> Details -> IO (Either Refusal Account)
create database owner details = change database owner $ do
  identifier <-
    Database.theRow
      """
      INSERT INTO accounts (owner_id, name, initial_cents, closing_day, due_day)
      VALUES ($1, $2, $3, $4, $5)
      RETURNING id
      """
      (Database.value owner <> detailsValues details)
      Database.column
      `Database.whenUnique` Duplicate
  pure Account{identifier, details, isRemoved = False}

-- | Replaces the content of an account that is in use.
update :: Database -> Owner -> UUID -> Details -> IO (Either Refusal ())
update database owner identifier details = change database owner $ do
  changed <-
    Database.execute
      """
      UPDATE accounts
      SET name = $3, initial_cents = $4, closing_day = $5, due_day = $6
      WHERE owner_id = $1 AND id = $2 AND NOT removed
      """
      (Database.value owner <> Database.value identifier <> detailsValues details)
      `Database.whenUnique` Duplicate
  changesOne (pure changed)

-- | Takes an account out of use, and keeps its name for the entries that have it.
remove :: Database -> Owner -> UUID -> IO (Either Refusal ())
remove database owner identifier =
  change database owner . changesOne $
    Database.execute
      "UPDATE accounts SET removed = true WHERE owner_id = $1 AND id = $2 AND NOT removed"
      (Database.value owner <> Database.value identifier)

-- | The transfers, the latest first.
latestTransfers
  :: Database
  -> Owner
  -> Int
  -- ^ how many, at most
  -> IO [Transfer]
latestTransfers database owner limit =
  Database.run database $
    Database.rows
      (transfersOf <> " ORDER BY occurred_on DESC, id DESC LIMIT $2")
      (Database.value owner <> Database.value limit)
      transferRow

-- | The transfers after a day, until another one, by day.
transfersBetween
  :: Database
  -> Owner
  -> Date
  -- ^ the day before the first one
  -> Date
  -- ^ the last day, included
  -> IO [Transfer]
transfersBetween database owner after to =
  Database.run database $
    Database.rows
      (transfersOf <> " AND occurred_on > $2 AND occurred_on <= $3 ORDER BY occurred_on, id")
      (Database.value owner <> Database.value after <> Database.value to)
      transferRow

-- | Records a transfer. A repeated request records nothing.
createTransfer
  :: Database
  -> Owner
  -> Maybe UUID
  -- ^ names the request, when the caller can repeat it
  -> TransferDetails
  -> IO (Either Refusal ())
createTransfer database owner request details = change database owner $ do
  inserted <-
    Database.query $
      Database.execute
        """
        INSERT INTO transfers (owner_id, request_id, from_account_id, to_account_id, amount_cents, occurred_on, note)
        VALUES ($1, $2, $3, $4, $5, $6, $7)
        ON CONFLICT (owner_id, request_id) WHERE request_id IS NOT NULL DO NOTHING
        """
        values
  if inserted > 0
    then checkTransfer owner details
    else do
      isSame <-
        Database.query $
          Database.theRow
            """
            SELECT EXISTS (
              SELECT 1 FROM transfers
              WHERE owner_id = $1 AND request_id = $2 AND from_account_id = $3 AND to_account_id = $4
                AND amount_cents = $5 AND occurred_on = $6 AND note = $7
            )
            """
            values
            Database.column
      unless isSame (Database.refuse AlreadySent)
 where
  values = Database.value owner <> Database.optional request <> transferValues details

-- | Replaces the content of a transfer.
updateTransfer :: Database -> Owner -> UUID -> TransferDetails -> IO (Either Refusal ())
updateTransfer database owner identifier details = change database owner $ do
  checkMovable owner identifier
  checkTransfer owner details
  changesOne $
    Database.execute
      """
      UPDATE transfers
      SET from_account_id = $3, to_account_id = $4, amount_cents = $5, occurred_on = $6, note = $7
      WHERE owner_id = $1 AND id = $2
      """
      (Database.value owner <> Database.value identifier <> transferValues details)

-- | Removes a transfer.
deleteTransfer :: Database -> Owner -> UUID -> IO (Either Refusal ())
deleteTransfer database owner identifier = change database owner $ do
  checkMovable owner identifier
  changesOne $
    Database.execute
      "DELETE FROM transfers WHERE owner_id = $1 AND id = $2"
      (Database.value owner <> Database.value identifier)

-- | Refuses the accounts that the owner never had, and a closed month.
checkTransfer :: Owner -> TransferDetails -> Write Refusal ()
checkTransfer owner details = do
  checkAccounts owner [Just details.from, Just details.to]
  checkOpen owner [Calendar.monthOf details.date]

-- | Refuses a transfer that does not exist or is in a closed month.
checkMovable :: Owner -> UUID -> Write Refusal ()
checkMovable owner identifier = do
  day <-
    Database.query $
      Database.firstRow
        "SELECT occurred_on FROM transfers WHERE owner_id = $1 AND id = $2"
        (Database.value owner <> Database.value identifier)
        Database.column
  maybe (Database.refuse NotFound) (checkOpen owner . pure . Calendar.monthOf) day

-- | Every account, by name.
selectAll :: Owner -> Query [Account]
selectAll owner =
  Database.rows
    ("SELECT " <> accountColumns <> " FROM accounts WHERE owner_id = $1 ORDER BY lower(name), id")
    (Database.value owner)
    accountRow

-- | Records accounts as they are.
insertAll :: Owner -> [Account] -> Query ()
insertAll owner items =
  void $
    Database.execute
      """
      INSERT INTO accounts (owner_id, id, name, initial_cents, removed, closing_day, due_day)
      SELECT $1, * FROM unnest($2::uuid[], $3::text[], $4::bigint[], $5::boolean[], $6::bigint[], $7::bigint[])
      """
      ( Database.value owner
          <> Database.many (map (.identifier) items)
          <> Database.many (map (.details.name) items)
          <> Database.many (map (.details.initial) items)
          <> Database.many (map (.isRemoved) items)
          <> Database.columns (fmap (.closingDay) . (.details.card)) items
          <> Database.columns (fmap (.dueDay) . (.details.card)) items
      )

-- | Every transfer, by day.
selectTransfers :: Owner -> Query [Transfer]
selectTransfers owner =
  Database.rows (transfersOf <> " ORDER BY occurred_on, id") (Database.value owner) transferRow

-- | Records transfers as they are.
insertTransfers :: Owner -> [Transfer] -> Query ()
insertTransfers owner items =
  void $
    Database.execute
      """
      INSERT INTO transfers (owner_id, id, from_account_id, to_account_id, amount_cents, occurred_on, note)
      SELECT $1, * FROM unnest($2::uuid[], $3::uuid[], $4::uuid[], $5::bigint[], $6::date[], $7::text[])
      """
      ( Database.value owner
          <> Database.many (map (.identifier) items)
          <> Database.many (map (.details.from) items)
          <> Database.many (map (.details.to) items)
          <> Database.many (map (.details.amount) items)
          <> Database.many (map (.details.date) items)
          <> Database.many (map (.details.note) items)
      )

accountColumns :: Text
accountColumns = "id, name, initial_cents, closing_day::bigint, due_day::bigint, removed"

accountRow :: Row Account
accountRow = Account <$> Database.column <*> detailsRow <*> Database.column
 where
  detailsRow = Details <$> Database.column <*> Database.column <*> cardRow
  cardRow = cardOf <$> Database.optionalColumn <*> Database.optionalColumn
  cardOf closingDay dueDay = Card <$> closingDay <*> dueDay

detailsValues :: Details -> Parameters
detailsValues details =
  Database.value details.name
    <> Database.value details.initial
    <> Database.optional (fmap (.closingDay) details.card)
    <> Database.optional (fmap (.dueDay) details.card)

transfersOf :: Text
transfersOf =
  "SELECT id, from_account_id, to_account_id, amount_cents, occurred_on, note FROM transfers WHERE owner_id = $1"

transferRow :: Row Transfer
transferRow =
  Transfer
    <$> Database.column
    <*> ( TransferDetails
            <$> Database.column
            <*> Database.column
            <*> Database.column
            <*> Database.column
            <*> Database.column
        )

transferValues :: TransferDetails -> Parameters
transferValues details =
  Database.value details.from
    <> Database.value details.to
    <> Database.value details.amount
    <> Database.value details.date
    <> Database.value details.note
