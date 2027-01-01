-- | How much a person can spend today without any of the next days going below zero.
module FinTrack.Ledger.Allowance
  ( Known (..)
  , Allowance (..)
  , Movement (..)
  , Cause (..)
  , allow
  , longestDays
  , lastDay
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Time.Calendar (addDays)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account
  ( Account (..)
  , AccountBalance (..)
  , Details (..)
  , Transfer (..)
  , TransferDetails (..)
  , statementCard
  )
import FinTrack.Ledger.Card (Card, Charge (..), Due (..), Position (..), chargeOf, dues)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), signedAmount)
import FinTrack.Ledger.Forecast (Expected (..), byMonth, expectedIn)
import FinTrack.Ledger.Recurring (Recurring)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | What the answer depends on.
data Known = Known
  { starting :: Cents
  -- ^ the balance of everything before the current month, the accounts included
  , transactions :: [Transaction]
  -- ^ every entry from the current month to the one of 'lastDay'
  , recurring :: [Recurring]
  , accounts :: [AccountBalance]
  , cardEntries :: [Transaction]
  -- ^ the entries of the cards within 'FinTrack.Ledger.Card.windowOfAnyCard'
  , transfers :: [Transfer]
  -- ^ the ones after today, until 'lastDay'
  , reserved :: Cents
  -- ^ what the person wants to put aside
  }

-- | How much can be spent, and the whole account behind it.
data Allowance = Allowance
  { amount :: Cents
  , missing :: Cents
  -- ^ how far below zero the tightest day goes when nothing is spent
  , cash :: Cents
  -- ^ what the person has today outside of the credit cards
  , reserved :: Cents
  , until :: Date
  -- ^ the last day that counts
  , tightest :: Date
  -- ^ the day with the least money
  , income :: Maybe Expected
  -- ^ the money that ends the wait, on the day after the last one. It does not count.
  , late :: [Expected]
  -- ^ the income that the month should already have. It does not count either: nobody can
  -- spend what did not arrive.
  , movements :: [Movement]
  -- ^ everything that changes the money until the last day, by day
  }
  deriving stock (Eq, Show)

-- | Money that comes in or goes out on one of the next days.
data Movement = Movement
  { date :: Date
  -- ^ today for what should have happened before
  , description :: Text
  , cause :: Cause
  , change :: Cents
  -- ^ negative when the money goes out
  , isRecorded :: Bool
  }
  deriving stock (Eq, Show)

-- | Why the money moves.
data Cause
  = Planned
  | -- | the statement of a credit card, which the description names
    StatementDue
  | -- | a transfer with a credit card, which the description names
    CardTransfer
  deriving stock (Bounded, Enum, Eq, Show)

-- | How many days count, at most. Every month has its income and its bills once in them.
longestDays :: Int
longestDays = 31

-- | The last day that may count.
lastDay :: Date -> Date
lastDay = daysAfter (longestDays - 1)

daysAfter :: Int -> Date -> Date
daysAfter count day = fromMaybe day (Calendar.dateOf (addDays (toInteger count) (Calendar.toDay day)))

-- | Finds the largest amount that leaves every day at zero or more, until the day before the
-- largest income of the next days. A small income on the way counts on its day, and does not
-- end the wait: it would hide the bills that come after it.
allow
  :: Date
  -- ^ today
  -> Known
  -> Allowance
allow today known =
  Allowance
    { amount = max Money.zero free
    , missing = max Money.zero (Money.negate free)
    , cash
    , reserved = known.reserved
    , until = end
    , tightest
    , income
    , late = filter (isLate today) outside
    , movements
    }
 where
  expected = expectedUntilTheEnd today known
  cards = [(one, card) | one <- known.accounts, Just card <- [statementCard one.account]]
  names = Map.fromList [(one.account.identifier, one.account.details.name) | (one, _) <- cards]
  (onCards, outside) = splitBy (\one -> maybe False (`Map.member` names) one.entry.account) expected
  income = largestIncome today outside
  end = maybe (lastDay today) (daysAfter (-1) . (.entry.date)) income
  movements =
    sortOn (\one -> (one.date, one.description)) $
      filter
        ((<= end) . (.date))
        ( mapMaybe (plannedOf today) outside
            <> mapMaybe (transferOf names) known.transfers
            <> concatMap (statementsOf today known.cardEntries onCards) cards
        )
  cash = cashOn today known (map fst cards)
  (lowest, tightest) = lowestOf today cash movements
  free = Money.subtract known.reserved lowest

splitBy :: (a -> Bool) -> [a] -> ([a], [a])
splitBy condition items = (filter condition items, filter (not . condition) items)

-- | What the months have and are about to have, until the last day that may count.
expectedUntilTheEnd :: Date -> Known -> [Expected]
expectedUntilTheEnd today known =
  [ one
  | month <- [Calendar.monthOf today .. Calendar.monthOf (lastDay today)]
  , one <- expectedIn month (Map.findWithDefault [] month recorded) known.recurring
  , one.entry.date <= lastDay today
  ]
 where
  recorded = byMonth known.transactions

-- | What the person has today, without the credit cards: what they owe is in the statements.
cashOn
  :: Date
  -> Known
  -> [AccountBalance]
  -- ^ the credit cards
  -> Cents
cashOn today known cards = Money.subtract (Money.total (map (.position.balance) cards)) everything
 where
  everything = known.starting <> Money.total (map signedAmount recorded)
  recorded = [one.entry | one <- known.transactions, one.entry.date <= today]

-- | The largest income after today. Among equal ones, the first to come.
largestIncome :: Date -> [Expected] -> Maybe Expected
largestIncome today expected =
  listToMaybe . sortOn (\one -> (Down one.entry.amount, one.entry.date)) $
    [one | one <- expected, one.entry.direction == Income, one.entry.date > today]

-- | Whether an income should be here, and nobody recorded it.
isLate :: Date -> Expected -> Bool
isLate today one = not one.isRecorded && one.entry.direction == Income && one.entry.date <= today

-- | What an entry still changes. An expense that the month is waiting for since an earlier
-- day is about to happen; a recorded entry is already in the balance.
plannedOf :: Date -> Expected -> Maybe Movement
plannedOf today expected
  | isLate today expected || (expected.isRecorded && entry.date <= today) = Nothing
  | otherwise =
      Just
        Movement
          { date = max today entry.date
          , description = entry.description
          , cause = Planned
          , change = signedAmount entry
          , isRecorded = expected.isRecorded
          }
 where
  entry = expected.entry

-- | What a transfer changes outside of the credit cards: nothing, unless it pays one of them or
-- takes money from it.
transferOf
  :: Map UUID Text
  -- ^ the names of the credit cards
  -> Transfer
  -> Maybe Movement
transferOf names transfer = case (cardOf details.from, cardOf details.to) of
  (Nothing, Just name) -> Just (movement name (Money.negate details.amount))
  (Just name, Nothing) -> Just (movement name details.amount)
  _ -> Nothing
 where
  details = transfer.details
  cardOf account = Map.lookup account names
  movement description change =
    Movement{date = details.date, description, cause = CardTransfer, change, isRecorded = True}

-- | What a credit card asks for on the next days. An entry that is still to be recorded is
-- already a part of its statement.
statementsOf
  :: Date
  -> [Transaction]
  -- ^ the entries of every card
  -> [Expected]
  -- ^ what the next days have on the cards
  -> (AccountBalance, Card)
  -> [Movement]
statementsOf today recorded expected (known, card) =
  [ Movement
      { date = max today due.on
      , description = known.account.details.name
      , cause = StatementDue
      , change = Money.negate due.amount
      , isRecorded = True
      }
  | due <- dues card today position known.account.details.initial (charges <> awaited)
  , due.amount > Money.zero
  ]
 where
  isHere entry = entry.account == Just known.account.identifier
  charges = [chargeOf one.entry | one <- recorded, isHere one.entry]
  awaited = [chargeOf one.entry | one <- expected, not one.isRecorded, isHere one.entry]
  -- The balance of the bank does not have what nobody recorded yet.
  position =
    Position
      { balance =
          Money.subtract (Money.total [one.amount | one <- awaited, one.date <= today]) known.position.balance
      , scheduled = known.position.scheduled
      }

-- | The least money that a day ends with, and the first day that has it.
lowestOf :: Date -> Cents -> [Movement] -> (Cents, Date)
lowestOf today cash movements = minimum (zip balances days)
 where
  byDay =
    Map.insertWith
      (<>)
      today
      Money.zero
      (Map.fromListWith (<>) [(one.date, one.change) | one <- movements])
  days = Map.keys byDay
  balances = drop 1 (scanl (<>) cash (Map.elems byDay))

instance ToJSON Allowance where
  toJSON one =
    object
      [ "amount_cents" .= one.amount
      , "missing_cents" .= one.missing
      , "cash_cents" .= one.cash
      , "reserved_cents" .= one.reserved
      , "until" .= one.until
      , "tightest_day" .= one.tightest
      , "income" .= one.income
      , "late" .= one.late
      , "movements" .= one.movements
      ]

instance ToJSON Movement where
  toJSON one =
    object
      [ "date" .= one.date
      , "description" .= one.description
      , "cause" .= one.cause
      , "change_cents" .= one.change
      , "recorded" .= one.isRecorded
      ]

instance ToJSON Cause where
  toJSON = \case
    Planned -> "entry"
    StatementDue -> "statement"
    CardTransfer -> "transfer"
