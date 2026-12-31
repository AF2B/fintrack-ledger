-- | What a person sees about a month, and what a search finds in all of them.
module FinTrack.Ledger.Month
  ( -- * Choosing entries
    Filter (..)
  , everything
  , AccountFilter (..)
  , accepts

    -- * A month
  , MonthView (..)
  , viewMonth
  , isClosed
  , BalancePoint (..)

    -- * Every month
  , Found (..)
  , search
  , maximumFound
  , emptyFound
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Category (Category)
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), signedAmount)
import FinTrack.Ledger.Summary
  ( CategoryTotal
  , Summary
  , Totals
  , ranking
  , spendingOf
  , summarize
  , summaryOf
  , totalOf
  )
import FinTrack.Ledger.Tag (TagTotal, hasTag, totalTags)
import FinTrack.Ledger.Words (plain)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | Which entries to list. A field without a value accepts everything.
data Filter = Filter
  { text :: Text
  -- ^ a part of the description or of the note
  , tag :: Maybe Text
  , account :: AccountFilter
  , category :: Maybe Category
  , direction :: Maybe Direction
  , from :: Maybe Date
  , to :: Maybe Date
  }

-- | Which accounts to accept.
data AccountFilter
  = AnyAccount
  | -- | Only what is in no account.
    WithoutAccount
  | OnlyAccount UUID

-- | Accepts every entry.
everything :: Filter
everything =
  Filter
    { text = ""
    , tag = Nothing
    , account = AnyAccount
    , category = Nothing
    , direction = Nothing
    , from = Nothing
    , to = Nothing
    }

-- | Whether an entry passes. Give it the filter only once: it prepares the text.
accepts :: Filter -> Entry -> Bool
accepts wanted = \entry ->
  maybe True (== entry.category) wanted.category
    && maybe True (== entry.direction) wanted.direction
    && maybe True (<= entry.date) wanted.from
    && maybe True (>= entry.date) wanted.to
    && hasAccount entry.account
    && maybe True (`hasTag` entry.note) wanted.tag
    && hasText entry
 where
  text = plain (Text.strip wanted.text)
  hasText entry =
    Text.null text || any (Text.isInfixOf text . plain) [entry.description, entry.note]
  hasAccount account = case wanted.account of
    AnyAccount -> True
    WithoutAccount -> isNothing account
    OnlyAccount only -> account == Just only

-- | Everything about one month. The totals always describe the whole month, whatever the
-- filter.
data MonthView = MonthView
  { month :: Month
  , closed :: Bool
  , transactions :: [Transaction]
  , count :: Int
  , summary :: Summary
  , spending :: [CategoryTotal]
  , tags :: [TagTotal]
  , balance :: [BalancePoint]
  }
  deriving stock (Eq, Show)

-- | The balance until the end of a day.
data BalancePoint = BalancePoint
  { date :: Date
  , balance :: Cents
  }
  deriving stock (Eq, Show)

-- | Derives the view of a month.
viewMonth
  :: Month
  -> Filter
  -- ^ the entries to list
  -> [Transaction]
  -- ^ every entry of the month, sorted by day
  -> MonthView
viewMonth month wanted transactions =
  MonthView
    { month
    , closed = isClosed transactions
    , transactions = filter (accepts wanted . (.entry)) transactions
    , count = length transactions
    , summary = summarize entries
    , spending = ranking (spendingOf entries)
    , tags = totalTags entries
    , balance = runningBalance entries
    }
 where
  entries = map (.entry) transactions

-- | Whether a month is closed, from its entries: it is closed as a whole.
isClosed :: [Transaction] -> Bool
isClosed = any (.isArchived)

-- | One point for each day that has entries.
runningBalance :: [Entry] -> [BalancePoint]
runningBalance entries = zipWith BalancePoint days (drop 1 (scanl (<>) Money.zero changes))
 where
  byDay = NonEmpty.groupBy (\left right -> left.date == right.date) entries
  days = [one.date | one :| _ <- byDay]
  changes = map (Money.total . fmap signedAmount) byDay

-- | What a search finds in every month. The parts of a long search join with '<>', from
-- the newest to the oldest.
data Found = Found
  { transactions :: [Transaction]
  -- ^ the latest ones, up to 'maximumFound'
  , count :: Int
  -- ^ how many were found, listed or not
  , totals :: Totals
  }
  deriving stock (Eq, Show)

-- | How many entries a search lists. The totals count all of them.
maximumFound :: Int
maximumFound = 200

-- | A search that found nothing.
emptyFound :: Found
emptyFound = Found{transactions = [], count = 0, totals = mempty}

instance Semigroup Found where
  newest <> oldest = length listed `seq` found
   where
    listed = take maximumFound (newest.transactions <> oldest.transactions)
    found =
      Found
        { transactions = listed
        , count = newest.count + oldest.count
        , totals = newest.totals <> oldest.totals
        }

-- | Finds the entries that a filter accepts, among some that go from the newest to the
-- oldest.
search :: Filter -> [Transaction] -> Found
search wanted transactions = length listed `seq` Found{transactions = listed, count, totals}
 where
  matches = filter (accepts wanted . (.entry)) transactions
  listed = take maximumFound matches
  (count, totals) = foldl' add (0, mempty) matches
  add (found, sums) transaction =
    let !more = found + 1
        !sum' = sums <> totalOf transaction.entry.direction transaction.entry.amount
     in (more, sum')

instance ToJSON MonthView where
  toJSON view =
    object
      [ "month" .= view.month
      , "closed" .= view.closed
      , "transactions" .= view.transactions
      , "count" .= view.count
      , "summary" .= view.summary
      , "spending" .= view.spending
      , "tags" .= view.tags
      , "balance" .= view.balance
      ]

instance ToJSON BalancePoint where
  toJSON point = object ["date" .= point.date, "balance_cents" .= point.balance]

instance ToJSON Found where
  toJSON found =
    object
      [ "transactions" .= found.transactions
      , "count" .= found.count
      , "summary" .= summaryOf found.totals
      ]
