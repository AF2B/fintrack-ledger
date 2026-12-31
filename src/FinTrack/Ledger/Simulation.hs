-- | Compares what goes on with what would happen in a scenario.
module FinTrack.Ledger.Simulation
  ( Known (..)
  , simulate
  , Simulation (..)
  , Outlook (..)
  , CardOutlook (..)
  , usualLiving
  , livingMonths
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (find)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account (Account (..), AccountBalance (..), Details (..), statementCard)
import FinTrack.Ledger.Card (Charge (..), Statement (..), chargeOf, statements)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Ledger.Forecast
  ( Forecast (..)
  , ForecastMonth (..)
  , accumulate
  , byMonth
  , missingFrom
  )
import FinTrack.Ledger.Month (isClosed)
import FinTrack.Ledger.Plan (Share (..))
import FinTrack.Ledger.Recurring (Details (..), Recurring (..))
import FinTrack.Ledger.Scenario
  ( MonthlyFlow (..)
  , PlanSettlement (..)
  , Purchase (..)
  , RecurringChange (..)
  , Scenario (..)
  , changeOf
  , isIn
  , pays
  , unchanged
  )
import FinTrack.Ledger.Summary (Summary (..), Totals, totalOf)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | What a simulation starts from.
data Known = Known
  { starting :: Cents
  -- ^ the balance of everything before the current month
  , transactions :: [Transaction]
  -- ^ the entries of the simulated months
  , recurring :: [Recurring]
  , living :: Map Month Cents
  -- ^ what each month spent besides installments and recurring entries, from 'livingMonths'
  -- before the current one
  , accounts :: [AccountBalance]
  -- ^ the removed ones too
  , cardEntries :: [Transaction]
  -- ^ the entries of the cards within 'FinTrack.Ledger.Card.windowOfAnyCard'
  }

-- | What goes on beside what would happen.
data Simulation = Simulation
  { living :: Cents
  -- ^ what each month has besides installments and recurring entries
  , current :: Outlook
  , changed :: Outlook
  , cards :: [CardOutlook]
  }
  deriving stock (Eq, Show)

-- | The balance of the next months, and what it says.
data Outlook = Outlook
  { forecast :: Forecast
  , average :: Cents
  -- ^ what is left of each month, rounded down to the cent
  , lowest :: Cents
  -- ^ the smallest balance that a month ends with
  , negative :: Maybe Month
  -- ^ the first month that ends below zero
  }
  deriving stock (Eq, Show)

-- | A statement that the purchases of a scenario make larger.
data CardOutlook = CardOutlook
  { account :: UUID
  , name :: Text
  , dueOn :: Date
  , current :: Cents
  , changed :: Cents
  }
  deriving stock (Eq, Show)

-- | How many months before the current one tell what a person usually spends.
livingMonths :: Int
livingMonths = 3

-- | Compares the next months as they are with the ones of a scenario.
simulate
  :: Date
  -- ^ today
  -> Known
  -> Scenario
  -> Either [Text] Simulation
  -- ^ the changes that no longer apply, such as @recurring[0]@, or the comparison: the person
  -- does not have what the change refers to, or the plan that it settles has no installment
  -- ahead
simulate today known scenario = case brokenLinks (Calendar.monthOf today) known scenario of
  [] ->
    Right
      Simulation
        { living
        , current = outlook (unchanged scenario.months)
        , changed = outlook scenario
        , cards = cardOutlooks today known scenario.purchases
        }
  broken -> Left broken
 where
  living = fromMaybe (usualLiving (Calendar.monthOf today) known.living) scenario.living
  outlook = outlookOf (Calendar.monthOf today) known living

-- | The average of what a person spent in the last 'livingMonths', besides installments and
-- recurring entries. The months before their first one do not count.
usualLiving
  :: Month
  -- ^ the month that is going on, which does not count
  -> Map Month Cents
  -- ^ what each month spent
  -> Cents
usualLiving current spent = case dropWhile (== Money.zero) amounts of
  [] -> Money.zero
  inUse -> Money.cents (Money.toInteger (Money.total inUse) `div` toInteger (length inUse))
 where
  amounts =
    [ Map.findWithDefault Money.zero (Calendar.addMonths (negate before) current) spent
    | before <- [livingMonths, livingMonths - 1 .. 1]
    ]

brokenLinks :: Month -> Known -> Scenario -> [Text]
brokenLinks current known scenario =
  Check.failures $
    zip (Check.placesOf "purchases") (map hasAccount scenario.purchases)
      <> zip (Check.placesOf "recurring") (map hasRecurring scenario.recurring)
      <> zip (Check.placesOf "settlements") (map hasPlan scenario.settlements)
 where
  hasAccount purchase = maybe True (`elem` map (.account.identifier) known.accounts) purchase.account
  hasRecurring change = change.identifier `elem` map (.identifier) known.recurring
  hasPlan settlement = any (\one -> pays current one settlement) known.transactions

-- | Adds up the months of a scenario.
outlookOf
  :: Month
  -- ^ the current one
  -> Known
  -> Cents
  -- ^ what each month spends besides installments and recurring entries
  -> Scenario
  -> Outlook
outlookOf current known living scenario =
  Outlook
    { forecast
    , average = Money.cents (Money.toInteger gained `div` toInteger scenario.months)
    , lowest = maybe known.starting minimum (nonEmpty balances)
    , negative = (.month) <$> find ((< Money.zero) . (.accumulated)) forecast.months
    }
 where
  forecast =
    accumulate
      known.starting
      [(month, totalsOf month) | month <- Calendar.monthsFrom scenario.months current]
  balances = map (.accumulated) forecast.months -- Rounding down never says that more is left than there is.
  gained = Money.total [one.summary.balance | one <- forecast.months]

  recorded = byMonth known.transactions
  totalsOf month =
    recordedTotals current known scenario month inMonth
      <> purchaseTotals month scenario.purchases
      <> livingTotals month inMonth
   where
    inMonth = Map.findWithDefault [] month recorded
  livingTotals month inMonth
    -- A closed month spends nothing else.
    | isClosed inMonth = mempty
    | month == current = totalOf Expense (max Money.zero (Money.subtract spentUntilNow living))
    | otherwise = totalOf Expense living
  spentUntilNow = Map.findWithDefault Money.zero current known.living

-- | What the purchases put in a month.
purchaseTotals :: Month -> [Purchase] -> Totals
purchaseTotals month purchases =
  mconcat
    [ totalOf Expense share.amount
    | purchase <- purchases
    , share <- purchase.shares
    , Calendar.monthOf share.date == month
    ]

-- | What a month has in a scenario, besides purchases and what the person usually spends.
recordedTotals :: Month -> Known -> Scenario -> Month -> [Transaction] -> Totals
recordedTotals current known scenario month recorded =
  foldMap (\one -> totalOf one.entry.direction one.entry.amount) (filter (not . isSettled) recorded)
    <> foldMap missingTotal (missingFrom month recorded known.recurring)
    <> foldMap (\flow -> totalOf flow.direction flow.amount) (filter (isIn month) scenario.monthly)
    <> (if month == current then foldMap settlementTotal scenario.settlements else mempty)
 where
  isSettled one = any (pays current one) scenario.settlements
  missingTotal one =
    totalOf
      one.details.direction
      (fromMaybe one.details.amount (changeOf scenario one.identifier month))
  settlementTotal settlement = totalOf (directionOf settlement) settlement.amount
  -- A plan is to pay or to receive.
  directionOf settlement =
    maybe Expense (.entry.direction) (find (\one -> pays current one settlement) known.transactions)

-- | The statements that receive a purchase, by card and day.
cardOutlooks :: Date -> Known -> [Purchase] -> [CardOutlook]
cardOutlooks today known purchases =
  [ CardOutlook
      { account = identifier
      , name = one.account.details.name
      , dueOn = before.dueOn
      , current = before.amount
      , changed = before.amount <> extra.amount
      }
  | one <- known.accounts
  , Just card <- [statementCard one.account]
  , let identifier = one.account.identifier
        recorded = [chargeOf entry.entry | entry <- known.cardEntries, entry.entry.account == Just identifier]
        added =
          [ Charge{date = share.date, amount = share.amount}
          | purchase <- purchases
          , purchase.account == Just identifier
          , share <- purchase.shares
          ]
        statementsWith = statements card today one.position
  , (before, extra) <- zip (statementsWith recorded) (statementsWith added)
  , extra.count > 0
  ]

instance ToJSON Simulation where
  toJSON simulation =
    object
      [ "living_cents" .= simulation.living
      , "current" .= simulation.current
      , "changed" .= simulation.changed
      , "cards" .= simulation.cards
      ]

instance ToJSON Outlook where
  toJSON one =
    object
      [ "starting_cents" .= one.forecast.starting
      , "months" .= one.forecast.months
      , "average_cents" .= one.average
      , "lowest_cents" .= one.lowest
      , "negative_month" .= one.negative
      ]

instance ToJSON CardOutlook where
  toJSON one =
    object
      [ "account" .= one.account
      , "name" .= one.name
      , "due_on" .= one.dueOn
      , "current_cents" .= one.current
      , "changed_cents" .= one.changed
      ]
