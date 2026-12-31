-- | Installment plans: a purchase divided into monthly entries.
module FinTrack.Ledger.Plan
  ( -- * Dividing
    Share (..)
  , divide
  , installments

    -- * Open plans
  , Plans (..)
  , Plan (..)
  , openPlans

    -- * Paying before the time
  , Settlement (..)
  , settle
  , anticipate
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..), described, paidOn)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | What one month takes of an amount.
data Share = Share
  { amount :: Cents
  , date :: Date
  }

-- | Divides an amount into monthly parts that add up to it.
divide
  :: Int
  -- ^ how many parts, from 2 to 120
  -> Cents
  -> Date
  -- ^ the day of the first one
  -> Either [Text] [Share]
  -- ^ the name of the invalid field, or the parts
divide count amount start
  | count < 2 || count > 120 = Left ["installments"]
  | otherwise = case Money.split count amount of
      Nothing -> Left ["amount_cents"]
      Just amounts
        | all isAccepted dates -> Right (zipWith Share amounts dates)
        | otherwise -> Left ["date"]
 where
  dates = [Calendar.addMonthsToDate later start | later <- [0 .. count - 1]]
  isAccepted = isJust . Calendar.dateOf . Calendar.toDay

-- | Divides an entry into monthly ones that add up to its amount.
installments :: Int -> Entry -> Either [Text] [Entry]
installments count entry = map placed <$> divide count entry.amount entry.date
 where
  placed :: Share -> Entry
  placed share = paidOn share.date share.amount entry

-- | An installment plan that still has something to pay.
data Plan = Plan
  { identifier :: UUID
  , description :: Text
  , category :: Category
  , total :: Cents
  , count :: Int
  , paidCount :: Int
  , remainingCount :: Int
  , remaining :: Cents
  , next :: Month
  , nextAmount :: Cents
  , account :: Maybe UUID
  -- ^ the one of the next installment
  }
  deriving stock (Eq, Show)

-- | Every open plan, and how much of the future their expenses already take.
data Plans = Plans
  { plans :: [Plan]
  , committed :: Cents
  , committedSoon :: Cents
  -- ^ only in the next 'soonMonths'
  }
  deriving stock (Eq, Show)

-- | How many months ahead the short-term commitment looks.
soonMonths :: Int
soonMonths = 3

-- | Groups installments into the plans that still have a future one.
openPlans
  :: Date
  -- ^ today: the installments of later months are still to be paid
  -> [Transaction]
  -- ^ every installment of the owner, in any order
  -> Plans
openPlans today transactions =
  Plans
    { plans = sortOn (\plan -> (plan.description, plan.identifier)) (map fst open)
    , committed = totalOf commitments
    , committedSoon = totalOf (filter ((<= soon) . monthOf) commitments)
    }
 where
  current = Calendar.monthOf today
  soon = Calendar.addMonths soonMonths current
  members =
    Map.fromListWith
      (flip (<>))
      [(place.plan, [(place, one)]) | one <- transactions, Just place <- [one.installment]]
  open = mapMaybe (openPlan current) (Map.elems members)
  -- Money to receive commits nothing.
  commitments = [ahead | ahead <- concatMap snd open, ahead.entry.direction == Expense]

-- | A plan and its installments ahead, when it has any.
openPlan :: Month -> [(Installment, Transaction)] -> Maybe (Plan, [Transaction])
openPlan current members = case ahead of
  [] -> Nothing
  (place, next) : _ ->
    Just
      ( Plan
          { identifier = place.plan
          , description = next.entry.description
          , category = next.entry.category
          , total = totalOf (map snd members)
          , count = place.count
          , paidCount = max 0 (place.count - length ahead - deletedAfter place (map fst members))
          , remainingCount = length ahead
          , remaining = totalOf (map snd ahead)
          , next = monthOf next
          , nextAmount = next.entry.amount
          , account = next.entry.account
          }
      , map snd ahead
      )
 where
  ahead = sortOn ((.entry.date) . snd) (filter (isAhead current . snd) members)

-- | How many installments past the next one a person deleted: they were neither paid nor are
-- they ahead.
deletedAfter :: Installment -> [Installment] -> Int
deletedAfter next members =
  max 0 (next.count - next.number - length (filter ((> next.number) . (.number)) members))

-- | What is in a closed month no longer changes.
isAhead :: Month -> Transaction -> Bool
isAhead current transaction = not transaction.isArchived && monthOf transaction > current

monthOf :: Transaction -> Month
monthOf transaction = Calendar.monthOf transaction.entry.date

totalOf :: [Transaction] -> Cents
totalOf = Money.total . map (.entry.amount)

-- | The effect of paying the rest of a plan at once.
data Settlement = Settlement
  { paid :: Transaction
  -- ^ replaces the installment with the same identifier
  , removed :: [UUID]
  -- ^ the installments whose amount went into the paid one
  }
  deriving stock (Eq, Show)

-- | Pays today everything that is left of a plan, in one entry: the installment of the
-- current month, or else the next one.
settle
  :: Date
  -- ^ today
  -> [Transaction]
  -- ^ the installments of the plan
  -> Either Refusal Settlement
settle today plan = case (find ((== current) . monthOf) plan, ahead) of
  (_, []) -> Left NothingAhead
  (Just now, _) -> settled now ahead
  (Nothing, next : later) -> settled next later
 where
  current = Calendar.monthOf today
  ahead = sortOn (.entry.date) (filter (isAhead current) plan)
  settled paid later
    -- A person may have raised the installments one by one.
    | not (Check.isAmount amount) = Left (Invalid ["amount_cents"])
    | otherwise =
        Right
          Settlement
            { paid = (moved settledMark today paid amount){installment = Nothing}
            , removed = map (.identifier) later
            }
   where
    amount = totalOf (paid : later)

-- | Moves the next installment of a plan to today.
anticipate
  :: Date
  -- ^ today
  -> Maybe Int
  -- ^ how many installments ahead the person was looking at, so that a repeated request does
  -- not move another one
  -> [Transaction]
  -- ^ the installments of the plan
  -> Either Refusal Transaction
anticipate today seen plan = case sortOn (.entry.date) (filter (isAhead (Calendar.monthOf today)) plan) of
  [] -> Left NothingAhead
  ahead@(next : _)
    | maybe False (/= length ahead) seen -> Left PlanChanged
    | otherwise -> Right (moved anticipatedMark today next next.entry.amount)

-- | The same entry on another day, with a mark that tells why.
moved :: Text -> Date -> Transaction -> Cents -> Transaction
moved mark date transaction amount =
  transaction{entry = described (marked mark entry.description) (paidOn date amount entry)}
 where
  entry = transaction.entry

settledMark, anticipatedMark :: Text
settledMark = " [QUITADO]"
anticipatedMark = " [ANTECIPADA]"

-- | Adds a mark that still fits in a description.
marked :: Text -> Text -> Text
marked mark description
  | mark `Text.isSuffixOf` description = description
  | otherwise = Text.take (Check.maximumDescription - Text.length mark) description <> mark

instance ToJSON Plans where
  toJSON open =
    object
      [ "plans" .= open.plans
      , "committed_cents" .= open.committed
      , "committed_soon_cents" .= open.committedSoon
      , "soon_months" .= soonMonths
      ]

instance ToJSON Plan where
  toJSON plan =
    object $
      [ "id" .= plan.identifier
      , "description" .= plan.description
      , "category" .= plan.category
      , "total_cents" .= plan.total
      , "count" .= plan.count
      , "paid_count" .= plan.paidCount
      , "remaining_count" .= plan.remainingCount
      , "remaining_cents" .= plan.remaining
      , "next_month" .= plan.next
      , "next_amount_cents" .= plan.nextAmount
      ]
        <> ["account" .= account | Just account <- [plan.account]]
