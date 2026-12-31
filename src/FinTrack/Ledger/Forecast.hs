-- | What the next months and days have, when nothing else happens.
module FinTrack.Ledger.Forecast
  ( -- * Balance of the next months
    Forecast (..)
  , ForecastMonth (..)
  , forecast
  , forecastMonths
  , accumulate

    -- * What a month has
  , Expected (..)
  , expectedIn
  , missingFrom
  , byMonth

    -- * Next days
  , upcoming
  , upcomingDays
  , upcomingEnd
  , StatementDue (..)
  , upcomingStatements
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Calendar (addDays)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account (Account (..), AccountBalance (..), Details (..), statementCard)
import FinTrack.Ledger.Card (Statement (..), chargeOf, statements)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), entryPairs, mayBeSameAccount)
import FinTrack.Ledger.Month (isClosed)
import FinTrack.Ledger.Recurring (Recurring (..), entryIn, isExpectedIn)
import FinTrack.Ledger.Summary (Summary (..), Totals, summaryOf, totalOf)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | The balance that the next months end with: only what is recorded or repeats every month
-- counts.
data Forecast = Forecast
  { starting :: Cents
  -- ^ the balance of everything before the first month
  , months :: [ForecastMonth]
  }
  deriving stock (Eq, Show)

-- | One month of a forecast.
data ForecastMonth = ForecastMonth
  { month :: Month
  , summary :: Summary
  , accumulated :: Cents
  }
  deriving stock (Eq, Show)

-- | How many months a forecast has, with the current one.
forecastMonths :: Int
forecastMonths = 6

-- | Adds up the next months.
forecast
  :: Cents
  -- ^ the balance of everything before the first month
  -> Month
  -- ^ the first month
  -> [Transaction]
  -- ^ every entry of the months
  -> [Recurring]
  -> Forecast
forecast starting first transactions recurring =
  accumulate starting [(month, totalsOf month) | month <- Calendar.monthsFrom forecastMonths first]
 where
  recorded = byMonth transactions
  totalsOf month =
    foldMap
      (totalsOfEntry . (.entry))
      (expectedIn month (Map.findWithDefault [] month recorded) recurring)
  totalsOfEntry entry = totalOf entry.direction entry.amount

-- | Accumulates the balance of months that follow each other.
accumulate :: Cents -> [(Month, Totals)] -> Forecast
accumulate starting totals = Forecast{starting, months = zipWith view summaries balances}
 where
  summaries = [(month, summaryOf one) | (month, one) <- totals]
  balances = drop 1 (scanl (<>) starting [summary.balance | (_, summary) <- summaries])
  view (month, summary) accumulated = ForecastMonth{month, summary, accumulated}

-- | An entry that a month has, or is about to have.
data Expected = Expected
  { entry :: Entry
  , isRecorded :: Bool
  -- ^ false when only the recurring entry exists, not yet the one of the month
  }
  deriving stock (Eq, Show)

-- | The entries of each month.
byMonth :: [Transaction] -> Map Month [Transaction]
byMonth transactions =
  Map.fromListWith (flip (<>)) [(Calendar.monthOf one.entry.date, [one]) | one <- transactions]

-- | What a month has, and what is missing from it.
expectedIn
  :: Month
  -> [Transaction]
  -- ^ every entry of the month
  -> [Recurring]
  -> [Expected]
expectedIn month recorded recurring =
  [Expected{entry = one.entry, isRecorded = True} | one <- recorded]
    <> [ Expected{entry = entryIn month missing.details, isRecorded = False}
       | missing <- missingFrom month recorded recurring
       ]

-- | The recurring entries that a month does not have yet. A closed month receives nothing
-- else.
missingFrom
  :: Month
  -> [Transaction]
  -- ^ every entry of the month
  -> [Recurring]
  -> [Recurring]
missingFrom month recorded recurring
  | isClosed recorded = []
  | otherwise = filter isMissing recurring
 where
  known = Map.fromListWith (<>) [(identityOf one.entry, [one.entry.account]) | one <- recorded]
  isMissing one = isExpectedIn month one && not (any (mayBeSameAccount entry.account) accounts)
   where
    entry = entryIn month one.details
    accounts = Map.findWithDefault [] (identityOf entry) known

-- | What tells whether a recurring entry was already recorded: neither the note nor the
-- account, which 'mayBeSameAccount' compares.
type Identity = (Text, Category, Direction, Cents, Date)

identityOf :: Entry -> Identity
identityOf entry = (entry.description, entry.category, entry.direction, entry.amount, entry.date)

-- | How many days ahead a person sees what is due.
upcomingDays :: Int
upcomingDays = 7

-- | The last of the next days.
upcomingEnd :: Date -> Date
upcomingEnd today = fromMaybe today (Calendar.dateOf (addDays (toInteger upcomingDays) (Calendar.toDay today)))

-- | The expenses of the next days, by day. What goes to a credit card is left out: a person
-- pays the statement, as 'upcomingStatements' tells.
upcoming
  :: Date
  -- ^ today
  -> [Transaction]
  -- ^ every entry of the months of these days
  -> [Recurring]
  -> [Account]
  -> [Expected]
upcoming today transactions recurring accounts =
  sortOn
    (\one -> (one.entry.date, one.entry.description))
    (concatMap (filter (isDue . (.entry)) . ofMonth) months)
 where
  end = upcomingEnd today
  months = [Calendar.monthOf today .. Calendar.monthOf end]
  recorded = byMonth transactions
  ofMonth month = expectedIn month (Map.findWithDefault [] month recorded) recurring
  cards = Set.fromList [Just one.identifier | one <- accounts, isJust (statementCard one)]
  isDue entry =
    entry.direction == Expense
      && entry.account `Set.notMember` cards
      && entry.date >= today
      && entry.date <= end

-- | A closed statement that a person still has to pay.
data StatementDue = StatementDue
  { account :: UUID
  , name :: Text
  , dueOn :: Date
  , remaining :: Cents
  , isOverdue :: Bool
  }
  deriving stock (Eq, Show)

-- | The closed statements that still need a payment and are due in the next days, by day. An
-- overdue one stays until it is paid or is too old for 'statements'. What the card already
-- owed when it was registered has no due day: only its statements tell it.
upcomingStatements
  :: Date
  -- ^ today
  -> [AccountBalance]
  -> [Transaction]
  -- ^ every entry of the cards within 'FinTrack.Ledger.Card.windowOfAnyCard', in any order
  -> [StatementDue]
upcomingStatements today accounts transactions =
  sortOn
    (\due -> (due.dueOn, due.name))
    [ StatementDue
        { account = known.account.identifier
        , name = known.account.details.name
        , dueOn = statement.dueOn
        , remaining
        , isOverdue = statement.dueOn < today
        }
    | known <- accounts
    , Just card <- [statementCard known.account]
    , statement <- statements card today known.position (chargesOf known.account.identifier)
    , let remaining = statement.remaining <> notFromBefore known.account statement.carried
    , remaining > Money.zero
    , statement.dueOn <= upcomingEnd today
    ]
 where
  charges =
    Map.fromListWith
      (<>)
      [(account, [chargeOf one.entry]) | one <- transactions, Just account <- [one.entry.account]]
  chargesOf account = Map.findWithDefault [] account charges
  notFromBefore account carried =
    max Money.zero (carried <> min Money.zero account.details.initial)

instance ToJSON Forecast where
  toJSON one = object ["starting_cents" .= one.starting, "months" .= one.months]

instance ToJSON ForecastMonth where
  toJSON one =
    object ["month" .= one.month, "summary" .= one.summary, "accumulated_cents" .= one.accumulated]

instance ToJSON Expected where
  toJSON expected = object (("recorded" .= expected.isRecorded :: Pair) : entryPairs expected.entry)

instance ToJSON StatementDue where
  toJSON due =
    object
      [ "account" .= due.account
      , "name" .= due.name
      , "due_on" .= due.dueOn
      , "remaining_cents" .= due.remaining
      , "overdue" .= due.isOverdue
      ]
