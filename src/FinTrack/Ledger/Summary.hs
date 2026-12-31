-- | Totals of what comes in and goes out.
module FinTrack.Ledger.Summary
  ( -- * Totals
    Totals (..)
  , totalOf

    -- * Summaries
  , Summary (..)
  , summaryOf
  , summarize

    -- * By category
  , CategoryTotal (..)
  , Spending
  , spendingOf
  , ranking
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import FinTrack.Category (Category)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Entry (Entry (..))
import FinTrack.Money (BasisPoints, Cents)
import FinTrack.Money qualified as Money

-- | What came in and what went out. Totals add up with '<>'.
data Totals = Totals
  { income :: Cents
  , expense :: Cents
  }
  deriving stock (Eq, Show)

instance Semigroup Totals where
  left <> right =
    Totals{income = left.income <> right.income, expense = left.expense <> right.expense}

instance Monoid Totals where
  mempty = Totals{income = Money.zero, expense = Money.zero}

-- | The totals of one amount.
totalOf :: Direction -> Cents -> Totals
totalOf direction amount = case direction of
  Income -> Totals{income = amount, expense = Money.zero}
  Expense -> Totals{income = Money.zero, expense = amount}

-- | Totals with what derives from them.
data Summary = Summary
  { income :: Cents
  , expense :: Cents
  , balance :: Cents
  , spendingRate :: BasisPoints
  -- ^ how much of the income was spent
  }
  deriving stock (Eq, Show)

-- | Derives the rest from the totals.
summaryOf :: Totals -> Summary
summaryOf totals =
  Summary
    { income = totals.income
    , expense = totals.expense
    , balance = Money.subtract totals.expense totals.income
    , spendingRate = Money.share totals.expense totals.income
    }

-- | Adds up entries.
summarize :: [Entry] -> Summary
summarize = summaryOf . foldl' add mempty
 where
  add totals entry = totals <> totalOf entry.direction entry.amount

-- | How much of the expenses one category took.
data CategoryTotal = CategoryTotal
  { category :: Category
  , total :: Cents
  , share :: BasisPoints
  }
  deriving stock (Eq, Show)

-- | How much was spent in each category.
type Spending = Map Category Cents

-- | Adds up the expenses of each category.
spendingOf :: [Entry] -> Spending
spendingOf entries =
  Map.fromListWith
    (<>)
    [(entry.category, entry.amount) | entry <- entries, entry.direction == Expense]

-- | The categories from the largest total to the smallest.
ranking :: Spending -> [CategoryTotal]
ranking spending =
  sortOn
    (\ranked -> (Down ranked.total, Category.code ranked.category))
    [ CategoryTotal{category, total, share = Money.share total whole}
    | (category, total) <- Map.toList spending
    ]
 where
  whole = Money.total spending

instance ToJSON Summary where
  toJSON summary =
    object
      [ "income_cents" .= summary.income
      , "expense_cents" .= summary.expense
      , "balance_cents" .= summary.balance
      , "spending_rate_bp" .= summary.spendingRate
      ]

instance ToJSON CategoryTotal where
  toJSON ranked =
    object ["category" .= ranked.category, "total_cents" .= ranked.total, "share_bp" .= ranked.share]
