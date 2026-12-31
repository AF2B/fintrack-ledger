-- | Closed months and imported files, and how they compare over time.
module FinTrack.Ledger.Archive
  ( -- * Archives
    Origin (..)
  , originCode
  , parseOrigin
  , Archive (..)
  , ImportedFile (..)
  , closingName

    -- * History
  , ArchivedTotal (..)
  , History (..)
  , ArchiveView (..)
  , MonthHistory (..)
  , YearHistory (..)
  , viewHistory
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withText, (.=))
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Entry (Entry)
import FinTrack.Ledger.Summary
  ( CategoryTotal
  , Spending
  , Summary (..)
  , Totals (..)
  , ranking
  , summaryOf
  , totalOf
  )
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money

-- | How an archive is born.
data Origin
  = -- | A person closed the month.
    Closing
  | -- | A person imported a file as history.
    Import
  deriving stock (Bounded, Enum, Eq, Show)

-- | The code of an origin in the database and in the answers.
originCode :: Origin -> Text
originCode = \case
  Closing -> "fechamento"
  Import -> "importacao"

-- | Reads what 'originCode' writes.
parseOrigin :: Text -> Maybe Origin
parseOrigin code = find ((== code) . originCode) [minBound ..]

-- | A closed month or an imported file.
data Archive = Archive
  { identifier :: UUID
  , name :: Text
  , origin :: Origin
  , month :: Maybe Month
  -- ^ only a closed month has it
  , registeredOn :: Date
  }
  deriving stock (Eq, Show)

-- | A file whose entries become history.
data ImportedFile = ImportedFile
  { name :: Text
  , entries :: [Entry]
  }

-- | The name of the archive of a closed month. It is also the name of the file that a person
-- exports, so that the same month is never archived twice.
closingName :: Month -> Text
closingName month = Calendar.renderMonth month <> ".xlsx"

-- | What the entries of an archive that share month, category and direction add up to.
data ArchivedTotal = ArchivedTotal
  { archive :: UUID
  , month :: Month
  , category :: Category
  , direction :: Direction
  , amount :: Cents
  , count :: Int
  }

-- | Everything that a person archived.
data History = History
  { archives :: [ArchiveView]
  , months :: [MonthHistory]
  , years :: [YearHistory]
  , summary :: Summary
  , spending :: [CategoryTotal]
  , count :: Int
  }
  deriving stock (Eq, Show)

-- | An archive with its totals.
data ArchiveView = ArchiveView
  { archive :: Archive
  , summary :: Summary
  , count :: Int
  }
  deriving stock (Eq, Show)

-- | One month of the history.
data MonthHistory = MonthHistory
  { month :: Month
  , summary :: Summary
  , spending :: [CategoryTotal]
  , accumulated :: Cents
  }
  deriving stock (Eq, Show)

-- | One year of the history. A year with fewer months does not compare with a whole one by the
-- totals, but by what each month has.
data YearHistory = YearHistory
  { year :: Integer
  , monthCount :: Int
  , summary :: Summary
  , monthlyIncome :: Cents
  , monthlyExpense :: Cents
  }
  deriving stock (Eq, Show)

-- | Derives the history of every archive.
viewHistory
  :: [Archive]
  -- ^ in the order to show
  -> [ArchivedTotal]
  -- ^ the totals of these archives, in any order
  -> History
viewHistory archives totals =
  History
    { archives = map viewOf archives
    , months
    , years = map yearOf (NonEmpty.groupBy sameYear months)
    , summary = summaryOf whole.totals
    , spending = ranking whole.spending
    , count = whole.count
    }
 where
  whole = foldMap tallyOf totals
  byArchive = tallyBy (.archive) totals
  months = accumulate (Map.toAscList (tallyBy (.month) totals))
  viewOf archive = ArchiveView{archive, summary = summaryOf tally.totals, count = tally.count}
   where
    tally = Map.findWithDefault mempty archive.identifier byArchive
  sameYear left right = Calendar.yearOf left.month == Calendar.yearOf right.month

-- | What some entries add up to.
data Tally = Tally
  { totals :: Totals
  , spending :: Spending
  , count :: Int
  }

instance Semigroup Tally where
  left <> right =
    Tally
      { totals = left.totals <> right.totals
      , spending = Map.unionWith (<>) left.spending right.spending
      , count = left.count + right.count
      }

instance Monoid Tally where
  mempty = Tally{totals = mempty, spending = Map.empty, count = 0}

tallyOf :: ArchivedTotal -> Tally
tallyOf total =
  Tally
    { totals = totalOf total.direction total.amount
    , spending = case total.direction of
        Expense -> Map.singleton total.category total.amount
        Income -> Map.empty
    , count = total.count
    }

tallyBy :: (Ord key) => (ArchivedTotal -> key) -> [ArchivedTotal] -> Map key Tally
tallyBy keyOf totals = Map.fromListWith (<>) [(keyOf total, tallyOf total) | total <- totals]

accumulate :: [(Month, Tally)] -> [MonthHistory]
accumulate tallies = zipWith view tallies (drop 1 (scanl (<>) Money.zero balances))
 where
  balances = [(summaryOf tally.totals).balance | (_, tally) <- tallies]
  view (month, tally) accumulated =
    MonthHistory
      { month
      , summary = summaryOf tally.totals
      , spending = ranking tally.spending
      , accumulated
      }

-- | The averages are rounded down to the cent: an average never adds up to a total.
yearOf :: NonEmpty MonthHistory -> YearHistory
yearOf months@(first :| _) =
  YearHistory
    { year = Calendar.yearOf first.month
    , monthCount
    , summary = summaryOf totals
    , monthlyIncome = perMonth totals.income
    , monthlyExpense = perMonth totals.expense
    }
 where
  monthCount = length months
  totals = foldMap (\one -> Totals{income = one.summary.income, expense = one.summary.expense}) months
  perMonth amount = Money.cents (Money.toInteger amount `div` toInteger monthCount)

instance ToJSON Origin where
  toJSON = toJSON . originCode

instance FromJSON Origin where
  parseJSON = withText "Origin" $ maybe (fail "unknown origin of an archive") pure . parseOrigin

instance ToJSON Archive where
  toJSON archive =
    object
      [ "id" .= archive.identifier
      , "name" .= archive.name
      , "origin" .= archive.origin
      , "month" .= archive.month
      , "registered_on" .= archive.registeredOn
      ]

instance ToJSON ArchiveView where
  toJSON view =
    object
      [ "id" .= view.archive.identifier
      , "name" .= view.archive.name
      , "origin" .= view.archive.origin
      , "month" .= view.archive.month
      , "registered_on" .= view.archive.registeredOn
      , "summary" .= view.summary
      , "count" .= view.count
      ]

instance ToJSON MonthHistory where
  toJSON one =
    object
      [ "month" .= one.month
      , "summary" .= one.summary
      , "spending" .= one.spending
      , "accumulated_cents" .= one.accumulated
      ]

instance ToJSON YearHistory where
  toJSON one =
    object
      [ "year" .= one.year
      , "month_count" .= one.monthCount
      , "summary" .= one.summary
      , "monthly_income_cents" .= one.monthlyIncome
      , "monthly_expense_cents" .= one.monthlyExpense
      ]

instance ToJSON History where
  toJSON history =
    object
      [ "archives" .= history.archives
      , "months" .= history.months
      , "years" .= history.years
      , "summary" .= history.summary
      , "spending" .= history.spending
      , "count" .= history.count
      ]
