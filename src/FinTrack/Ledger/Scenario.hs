-- | What a person thinks about doing with their money.
module FinTrack.Ledger.Scenario
  ( Draft
  , check
  , Scenario (..)
  , unchanged

    -- * Changes
  , Purchase (..)
  , MonthlyFlow (..)
  , isIn
  , RecurringChange (..)
  , changeOf
  , PlanSettlement (..)
  , pays
  )
where

import Data.Aeson (FromJSON (..))
import Data.Either (fromLeft)
import Data.List (find, sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..))
import FinTrack.Ledger.Plan (Share (..), divide)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields qualified as Fields

-- | What a person thinks about doing. Without any change, it is what already goes on.
data Scenario = Scenario
  { months :: Int
  -- ^ how many months to look at, with the current one
  , living :: Maybe Cents
  -- ^ what the person spends in a month besides installments and recurring entries, when it
  -- is not the usual
  , purchases :: [Purchase]
  , monthly :: [MonthlyFlow]
  , recurring :: [RecurringChange]
  , settlements :: [PlanSettlement]
  }

-- | A scenario without any change.
unchanged :: Int -> Scenario
unchanged months =
  Scenario{months, living = Nothing, purchases = [], monthly = [], recurring = [], settlements = []}

-- | Something to buy, at once or in monthly installments.
data Purchase = Purchase
  { shares :: [Share]
  , account :: Maybe UUID
  -- ^ what pays for it
  }

-- | Money that starts to come in or to go out every month.
data MonthlyFlow = MonthlyFlow
  { direction :: Direction
  , amount :: Cents
  , from :: Month
  , until :: Maybe Month
  -- ^ the last month, when it ends
  }

-- | Whether a month has the money of a flow.
isIn :: Month -> MonthlyFlow -> Bool
isIn month flow = flow.from <= month && maybe True (>= month) flow.until

-- | Another amount for a recurring entry. The months that already received the entry stay as
-- they are.
data RecurringChange = RecurringChange
  { identifier :: UUID
  , amount :: Cents
  -- ^ zero when the entry ends
  , from :: Month
  }

-- | The amount that a recurring entry has in a month, when a change already started.
changeOf :: Scenario -> UUID -> Month -> Maybe Cents
changeOf scenario identifier month =
  (.amount) <$> find applies (sortOn (Down . (.from)) (reverse scenario.recurring))
 where
  applies change = change.identifier == identifier && change.from <= month

-- | Pays, or receives, today what is left of an installment plan.
data PlanSettlement = PlanSettlement
  { plan :: UUID
  , amount :: Cents
  -- ^ what is asked for it, which may have a discount
  }

-- | Whether an entry is an installment ahead of the plan. The one of the current month is paid
-- on its own.
pays :: Month -> Transaction -> PlanSettlement -> Bool
pays current transaction settlement =
  not transaction.isArchived
    && fmap (.plan) transaction.installment == Just settlement.plan
    && Calendar.monthOf transaction.entry.date > current

-- | A scenario before any check.
data Draft = Draft
  { months :: Int
  , living :: Maybe Cents
  , purchases :: [PurchaseDraft]
  , monthly :: [FlowDraft]
  , recurring :: [ChangeDraft]
  , settlements :: [SettlementDraft]
  }

data PurchaseDraft = PurchaseDraft
  { amount :: Cents
  , installments :: Int
  , date :: Maybe Date
  , account :: Maybe UUID
  }

data FlowDraft = FlowDraft
  { direction :: Maybe Direction
  , amount :: Cents
  , from :: Maybe Month
  , until :: Maybe Month
  }

data ChangeDraft = ChangeDraft
  { identifier :: Maybe UUID
  , amount :: Cents
  , from :: Maybe Month
  }

data SettlementDraft = SettlementDraft
  { plan :: Maybe UUID
  , amount :: Cents
  }

-- | Accepts a scenario.
check
  :: Date
  -- ^ today: nothing is bought before it
  -> Draft
  -> Either [Text] Scenario
  -- ^ the invalid fields and items, such as @purchases[1]@, or the scenario
check today draft = case (purchases, monthly, recurring, settlements, invalid) of
  (Right purchases', Right monthly', Right recurring', Right settlements', []) ->
    Right
      Scenario
        { months = draft.months
        , living = draft.living
        , purchases = purchases'
        , monthly = monthly'
        , recurring = recurring'
        , settlements = settlements'
        }
  _ ->
    Left $
      invalid
        <> failuresOf purchases
        <> failuresOf monthly
        <> failuresOf recurring
        <> failuresOf settlements
 where
  purchases = Check.checkAll "purchases" (map (checkPurchase today) draft.purchases)
  monthly = Check.checkAll "monthly" (map checkFlow draft.monthly)
  recurring = Check.checkAll "recurring" (map checkChange draft.recurring)
  settlements = Check.checkAll "settlements" (map checkSettlement draft.settlements)
  failuresOf :: Either [Text] a -> [Text]
  failuresOf = fromLeft []
  invalid =
    Check.failures
      [ ("months", draft.months >= 1 && draft.months <= maximumMonths)
      , ("living_cents", maybe True isAmountOrNothing draft.living)
      , ("purchases", isShort draft.purchases)
      , ("monthly", isShort draft.monthly)
      , ("recurring", isShort draft.recurring)
      , ("settlements", isShort draft.settlements)
      ]

-- | How far ahead a simulation goes, with the current month.
maximumMonths :: Int
maximumMonths = 24

isShort :: [item] -> Bool
isShort items = length items <= 20

isAmountOrNothing :: Cents -> Bool
isAmountOrNothing amount = amount == Money.zero || Check.isAmount amount

checkPurchase :: Date -> PurchaseDraft -> Maybe Purchase
checkPurchase today draft = case draft.date of
  Just date
    | date >= today && Check.isAmount draft.amount ->
        either (const Nothing) (\shares -> Just Purchase{shares, account = draft.account}) (sharesFrom date)
  _ -> Nothing
 where
  sharesFrom date
    | draft.installments == 1 = Right [Share{amount = draft.amount, date}]
    | otherwise = divide draft.installments draft.amount date

checkFlow :: FlowDraft -> Maybe MonthlyFlow
checkFlow draft = case (draft.direction, draft.from) of
  (Just direction, Just from)
    | Check.isAmount draft.amount && maybe True (>= from) draft.until ->
        Just MonthlyFlow{direction, amount = draft.amount, from, until = draft.until}
  _ -> Nothing

checkChange :: ChangeDraft -> Maybe RecurringChange
checkChange draft = case (draft.identifier, draft.from) of
  (Just identifier, Just from)
    | isAmountOrNothing draft.amount -> Just RecurringChange{identifier, amount = draft.amount, from}
  _ -> Nothing

checkSettlement :: SettlementDraft -> Maybe PlanSettlement
checkSettlement draft = case draft.plan of
  Just plan | Check.isAmount draft.amount -> Just PlanSettlement{plan, amount = draft.amount}
  _ -> Nothing

instance FromJSON Draft where
  parseJSON =
    Fields.record "Scenario" $
      Draft
        <$> Fields.withDefault "months" 0
        <*> Fields.optional "living_cents"
        <*> Fields.withDefault "purchases" []
        <*> Fields.withDefault "monthly" []
        <*> Fields.withDefault "recurring" []
        <*> Fields.withDefault "settlements" []

instance FromJSON PurchaseDraft where
  parseJSON =
    Fields.record "Purchase" $
      PurchaseDraft
        <$> Fields.withDefault "amount_cents" Money.zero
        <*> Fields.withDefault "installments" 0
        <*> Fields.optional "date"
        <*> Check.link "account"

instance FromJSON FlowDraft where
  parseJSON =
    Fields.record "MonthlyFlow" $
      FlowDraft
        <$> Fields.optional "direction"
        <*> Fields.withDefault "amount_cents" Money.zero
        <*> Fields.optional "from"
        <*> Fields.optional "until"

instance FromJSON ChangeDraft where
  parseJSON =
    Fields.record "RecurringChange" $
      ChangeDraft
        <$> Check.link "id"
        <*> Fields.withDefault "amount_cents" Money.zero
        <*> Fields.optional "from"

instance FromJSON SettlementDraft where
  parseJSON =
    Fields.record "PlanSettlement" $
      SettlementDraft <$> Check.link "plan_id" <*> Fields.withDefault "amount_cents" Money.zero
