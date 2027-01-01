-- | Credit cards and their statements.
module FinTrack.Ledger.Card
  ( Card (..)
  , cardFailures
  , Position (..)
  , Charge (..)
  , chargeOf
  , Statement (..)
  , statements
  , statementEntries
  , Due (..)
  , dues

    -- * Which entries a statement needs
  , window
  , windowOfAnyCard
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.List (mapAccumL, mapAccumR)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), signedAmount)
import FinTrack.Ledger.Month (Found, everything, search)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields qualified as Fields

-- | When the statements of a credit card close and are due. A shorter month uses its last
-- day.
data Card = Card
  { closingDay :: Int
  , dueDay :: Int
  }
  deriving stock (Eq, Show)

-- | The names of the fields of a card that are not valid.
cardFailures :: Card -> [Text]
cardFailures card = Check.failures [("closing_day", isDay card.closingDay), ("due_day", isDay card.dueDay)]
 where
  isDay day = day >= 1 && day <= 31

-- | The money of an account.
data Position = Position
  { balance :: Cents
  -- ^ what it has today
  , scheduled :: Cents
  -- ^ what the transfers of the next days bring
  }
  deriving stock (Eq, Show)

-- | What a purchase adds to a statement, or a refund takes from it.
data Charge = Charge
  { date :: Date
  , amount :: Cents
  }

-- | The charge of an entry of a card.
chargeOf :: Entry -> Charge
chargeOf entry = Charge{date = entry.date, amount = Money.negate (signedAmount entry)}

-- | What a credit card charges at once.
data Statement = Statement
  { closesOn :: Date
  -- ^ the first day whose purchases go to the next statement
  , dueOn :: Date
  , count :: Int
  , amount :: Cents
  -- ^ negative when the refunds are larger than the purchases
  , closed :: Bool
  , remaining :: Cents
  -- ^ what a closed statement still needs, and zero for the others. What the card receives
  -- pays the oldest statement first.
  , scheduled :: Cents
  -- ^ what a payment of the next days covers. The remaining does not have it, so that
  -- nobody pays the same statement twice.
  , carried :: Cents
  -- ^ what is still owed from before the first statement of the list, which has it: a
  -- payment covers it before anything else
  }
  deriving stock (Eq, Show)

-- | How many closed statements a person still checks.
pastStatements :: Int
pastStatements = 2

-- | How many statements ahead show where the next installments fall.
futureStatements :: Int
futureStatements = 3

-- | The last closed statements, the open one and the next ones.
statements
  :: Card
  -> Date
  -- ^ the day that tells which statement is open
  -> Position
  -- ^ what the card has, negative when it is owed
  -> [Charge]
  -- ^ every charge of the card within its 'window', in any order
  -> [Statement]
statements card today position charges = share debt position.scheduled past <> rest
 where
  first = Calendar.addMonths (negate pastStatements) (closingOf card today)
  (past, rest) = splitAt pastStatements (map statement [0 .. pastStatements + futureStatements])
  placeOf charge = Calendar.monthsUntil (closingOf card charge.date) first
  placed = Map.fromListWith (<>) [(placeOf charge, [charge.amount]) | charge <- charges]
  open =
    Money.total
      [charge.amount | charge <- charges, placeOf charge == pastStatements, charge.date <= today]
  debt = Money.negate (position.balance <> open)
  statement place =
    Statement
      { closesOn
      , dueOn = dueDate card month
      , count = length amounts
      , amount = Money.total amounts
      , closed = closesOn <= today
      , remaining = Money.zero
      , scheduled = Money.zero
      , carried = Money.zero
      }
   where
    month = Calendar.addMonths place first
    closesOn = Calendar.dayIn month card.closingDay
    amounts = Map.findWithDefault [] place placed

-- | Splits what is owed among the closed statements, from the newest to the oldest: the
-- oldest is the first one that a payment covers. What does not fit in any of them is older
-- than all.
share
  :: Cents
  -- ^ what is owed today
  -> Cents
  -- ^ the payments of the next days
  -> [Statement]
  -- ^ the closed statements, from the oldest to the newest
  -> [Statement]
share debt scheduled closed = case mapAccumR take' debt closed of
  (older, oldest : others) -> oldest{carried = positive (Money.subtract scheduled older)} : others
  (_, []) -> []
 where
  take' owed statement = (Money.subtract statement.amount owed, statement{remaining, scheduled = covered})
   where
    amount = positive statement.amount
    remaining = min amount (positive (Money.subtract scheduled owed))
    covered = Money.subtract remaining (min amount (positive owed))

-- | What a credit card asks for on a day.
data Due = Due
  { on :: Date
  , amount :: Cents
  }
  deriving stock (Eq, Show)

-- | What is still to be paid on the due day of each statement, the closed ones first. A refund
-- and a payment that came early are taken from the next statements.
--
-- What the card already owed when it was registered has no due day, and is left out.
dues
  :: Card
  -> Date
  -- ^ the day that tells which statement is open
  -> Position
  -> Cents
  -- ^ what the card started with, negative when it was already owed
  -> [Charge]
  -- ^ every charge of the card within its 'window', in any order
  -> [Due]
dues card today position initial charges = map closedDue closed <> snd (mapAccumL openDue settled (zip owedAfter others))
 where
  (closed, others) = span (.closed) (statements card today position charges)
  settled = Money.total [one.remaining <> one.carried | one <- closed]
  closedDue one =
    Due{on = one.dueOn, amount = one.remaining <> positive (one.carried <> min Money.zero initial)}
  -- What is owed once each statement closes, when nothing else is paid.
  owedAfter = drop 1 (scanl (<>) owedToday (map ahead others))
  owedToday = Money.negate (position.balance <> position.scheduled)
  ahead one = Money.total [charge.amount | charge <- charges, charge.date > today, isOf one charge]
  isOf one charge = Calendar.monthOf one.closesOn == closingOf card charge.date
  openDue paid (owed, one) = (paid <> amount, Due{on = one.dueOn, amount})
   where
    amount = positive (Money.subtract paid owed)

positive :: Cents -> Cents
positive = max Money.zero

-- | What is in the statement that closes on a day, with its totals.
statementEntries
  :: Card
  -> Date
  -- ^ when the statement closes
  -> [Transaction]
  -- ^ every entry of the card in the month of that day and in the one before, sorted by day
  -> Either Refusal Found
  -- ^ 'NotFound' when no statement closes on that day
statementEntries card closesOn transactions
  | closesOn /= Calendar.dayIn month card.closingDay = Left NotFound
  | otherwise = Right (search everything (reverse (filter isInside transactions)))
 where
  month = Calendar.monthOf closesOn
  isInside transaction = closingOf card transaction.entry.date == month

-- | The first and the last month that have the entries of 'statements'.
window :: Card -> Date -> (Month, Month)
window card today = windowAround (closingOf card today)

-- | The months that have the entries of the statements of any card: the open one closes in
-- this month or in the next one.
windowOfAnyCard :: Date -> (Month, Month)
windowOfAnyCard today = (first, last')
 where
  month = Calendar.monthOf today
  (first, _) = windowAround month
  (_, last') = windowAround (Calendar.addMonths 1 month)

-- | The oldest statement starts in the month before the one it closes in.
windowAround :: Month -> (Month, Month)
windowAround open =
  (Calendar.addMonths (negate pastStatements - 1) open, Calendar.addMonths futureStatements open)

-- | The month in which the statement of a purchase closes. A purchase on the closing day
-- goes to the next one.
closingOf :: Card -> Date -> Month
closingOf card day
  | day >= Calendar.dayIn month card.closingDay = Calendar.addMonths 1 month
  | otherwise = month
 where
  month = Calendar.monthOf day

-- | A statement is due in the month it closes, or in the next one when the due day comes
-- first.
dueDate :: Card -> Month -> Date
dueDate card closing
  | card.dueDay > card.closingDay = Calendar.dayIn closing card.dueDay
  | otherwise = Calendar.dayIn (Calendar.addMonths 1 closing) card.dueDay

instance ToJSON Card where
  toJSON card = object ["closing_day" .= card.closingDay, "due_day" .= card.dueDay]

instance FromJSON Card where
  parseJSON =
    Fields.record "Card" $
      Card <$> Fields.withDefault "closing_day" 0 <*> Fields.withDefault "due_day" 0

instance ToJSON Statement where
  toJSON statement =
    object
      [ "closes_on" .= statement.closesOn
      , "due_on" .= statement.dueOn
      , "count" .= statement.count
      , "amount_cents" .= statement.amount
      , "closed" .= statement.closed
      , "remaining_cents" .= statement.remaining
      , "scheduled_cents" .= statement.scheduled
      , "carried_cents" .= statement.carried
      , "payable_cents" .= (statement.remaining <> statement.carried)
      ]
