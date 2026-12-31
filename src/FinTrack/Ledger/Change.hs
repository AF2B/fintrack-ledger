-- | How the expenses of a month changed since the month before.
module FinTrack.Ledger.Change
  ( Changes (..)
  , Change (..)
  , CategoryChange (..)
  , compareMonths
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.List (sortOn)
import Data.Map.Merge.Strict qualified as Map
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Category qualified as Category
import FinTrack.Ledger.Entry (Entry (..))
import FinTrack.Ledger.Summary (Spending, spendingOf)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | The expenses of a month beside the ones of the month before.
data Changes = Changes
  { previous :: Month
  , until :: Maybe Date
  -- ^ the last day that counts in this month, when it does not count whole. The month
  -- before counts until the same day.
  , expense :: Change
  , categories :: [CategoryChange]
  -- ^ the ones whose total changed, from the largest change to the smallest
  }
  deriving stock (Eq, Show)

-- | A total in a month and in the one before.
data Change = Change
  { total :: Cents
  , previous :: Cents
  }
  deriving stock (Eq, Show)

-- | How the expenses of a category changed.
data CategoryChange = CategoryChange
  { category :: Category
  , change :: Change
  }
  deriving stock (Eq, Show)

-- | It is negative when the total got smaller.
differenceOf :: Change -> Cents
differenceOf change = Money.subtract change.previous change.total

-- | Compares two months. In the month that is still going on, both count only until today:
-- a part of a month always looks cheaper than a whole one.
compareMonths
  :: Date
  -- ^ today
  -> Month
  -- ^ the month to compare with the one before
  -> [Entry]
  -- ^ its entries
  -> [Entry]
  -- ^ the entries of the month before
  -> Changes
compareMonths today month current before =
  Changes
    { previous
    , until = if isGoingOn then Just today else Nothing
    , expense =
        Change
          { total = Money.total (Map.map (.total) byCategory)
          , previous = Money.total (Map.map (.previous) byCategory)
          }
    , categories =
        sortOn
          (\changed -> (Down (Money.magnitude (differenceOf changed.change)), Category.code changed.category))
          [ CategoryChange{category, change}
          | (category, change) <- Map.toList byCategory
          , differenceOf change /= Money.zero
          ]
    }
 where
  previous = Calendar.addMonths (-1) month
  -- On its last day the month is whole, even when the one before was longer.
  isGoingOn = month == Calendar.monthOf today && today /= lastDayOf month
  (last', previousLast)
    | isGoingOn = (today, Calendar.addMonthsToDate (-1) today)
    | otherwise = (lastDayOf month, lastDayOf previous)
  byCategory = beside (spendingUntil last' current) (spendingUntil previousLast before)

lastDayOf :: Month -> Date
lastDayOf month = Calendar.dayIn month 31

spendingUntil :: Date -> [Entry] -> Spending
spendingUntil last' = spendingOf . filter ((<= last') . (.date))

beside :: Spending -> Spending -> Map.Map Category Change
beside =
  Map.merge
    (Map.mapMissing (\_ total -> Change{total, previous = Money.zero}))
    (Map.mapMissing (\_ previous -> Change{total = Money.zero, previous}))
    (Map.zipWithMatched (\_ total previous -> Change{total, previous}))

changePairs :: Change -> [Pair]
changePairs change =
  [ "total_cents" .= change.total
  , "previous_cents" .= change.previous
  , "difference_cents" .= differenceOf change
  ]

instance ToJSON Change where
  toJSON = object . changePairs

instance ToJSON CategoryChange where
  toJSON changed = object ("category" .= changed.category : changePairs changed.change)

instance ToJSON Changes where
  toJSON changes =
    object
      [ "previous_month" .= changes.previous
      , "until" .= changes.until
      , "expense" .= changes.expense
      , "categories" .= changes.categories
      ]
