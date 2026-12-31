{-# LANGUAGE MultilineStrings #-}

-- | Keeps the purchases in installments.
module FinTrack.Ledger.Store.Plans
  ( installments
  , create
  , settle
  , anticipate
  , delete
  )
where

import Control.Monad (void, when)
import Control.Monad.Except (liftEither)
import Data.Foldable (for_)
import Data.Maybe (listToMaybe)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..))
import FinTrack.Ledger.Plan (Settlement (..))
import FinTrack.Ledger.Plan qualified as Plan
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Entries (recordedBefore)
import FinTrack.Ledger.Store.Line (line)
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Service.Database (Database, Write)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | Every installment, each plan in order.
installments :: Database -> Owner -> IO [Transaction]
installments database owner =
  Database.run database $
    Line.select owner "AND plan_id IS NOT NULL ORDER BY plan_id, installment_number" mempty

-- | Records the installments of a plan, in order. A repeated request records nothing.
create
  :: Database
  -> Owner
  -> Maybe UUID
  -- ^ names the request, when the caller can repeat it, and then the plan
  -> [Entry]
  -> IO (Either Refusal ())
create database owner request entries = change database owner $ do
  -- What is in a closed month was recorded too.
  recorded <-
    recordedBefore
      (Line.select owner "AND plan_id = $2 ORDER BY installment_number" . Database.value)
      request
      entries
  when (null recorded) $ do
    -- The installments only differ by amount and day.
    for_ (listToMaybe entries) $ \entry -> checkPlace owner entry.category entry.account
    checkOpen owner (map (Calendar.monthOf . (.date)) entries)
    plan <- maybe (Database.query newPlan) pure request
    void . Database.query $
      Line.insert
        owner
        [ (line entry){Line.installment = Just Installment{plan, number, count = length entries}}
        | (number, entry) <- zip [1 ..] entries
        ]
 where
  newPlan = Database.theRow "SELECT uuidv7()" mempty Database.column

-- | Pays today what is left of a plan, as 'Plan.settle' tells.
settle
  :: Database
  -> Owner
  -> UUID
  -> Date
  -- ^ today
  -> IO (Either Refusal ())
settle database owner plan today = change database owner $ do
  open <- openInstallments owner plan
  checkOpen owner [Calendar.monthOf today]
  settlement <- liftEither (Plan.settle today open)
  Database.query $ do
    _ <-
      Database.execute
        "DELETE FROM transactions WHERE owner_id = $1 AND id = ANY($2)"
        (Database.value owner <> Database.many settlement.removed)
    void $
      Database.execute
        """
        UPDATE transactions
        SET description = $3, amount_cents = $4, occurred_on = $5,
          plan_id = NULL, installment_number = NULL, installment_count = NULL
        WHERE owner_id = $1 AND id = $2
        """
        ( Database.value owner
            <> Database.value settlement.paid.identifier
            <> Database.value settlement.paid.entry.description
            <> Database.value settlement.paid.entry.amount
            <> Database.value settlement.paid.entry.date
        )

-- | Pays today the next installment of a plan, as 'Plan.anticipate' tells.
anticipate
  :: Database
  -> Owner
  -> UUID
  -> Maybe Int
  -- ^ how many installments the person saw ahead
  -> Date
  -- ^ today
  -> IO (Either Refusal ())
anticipate database owner plan seenAhead today = change database owner $ do
  open <- openInstallments owner plan
  checkOpen owner [Calendar.monthOf today]
  next <- liftEither (Plan.anticipate today seenAhead open)
  changesOne $
    Database.execute
      "UPDATE transactions SET description = $3, occurred_on = $4 WHERE owner_id = $1 AND id = $2"
      ( Database.value owner
          <> Database.value next.identifier
          <> Database.value next.entry.description
          <> Database.value next.entry.date
      )

-- | Removes the installments of a plan that are not in a closed month.
delete :: Database -> Owner -> UUID -> IO (Either Refusal ())
delete database owner plan =
  change database owner . changesOne $
    Database.execute
      "DELETE FROM transactions WHERE owner_id = $1 AND plan_id = $2 AND archive_id IS NULL"
      (Database.value owner <> Database.value plan)

-- | The installments of a plan that are not in a closed month. There must be one.
openInstallments :: Owner -> UUID -> Write Refusal [Transaction]
openInstallments owner plan = do
  open <-
    Database.query $
      Line.select
        owner
        "AND plan_id = $2 AND archive_id IS NULL ORDER BY occurred_on, id"
        (Database.value plan)
  open <$ when (null open) (Database.refuse NotFound)
