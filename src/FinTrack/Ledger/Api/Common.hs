-- | What every group of routes needs to answer.
module FinTrack.Ledger.Api.Common
  ( Dependencies (..)
  , currentDay

    -- * Answers
  , accepted
  , done
  , found
  , checked
  , explain

    -- * What many routes read
  , InMonth
  , maximumBatch
  , everyCategory
  , selected
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Containers.ListUtils (nubOrd)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Ledger.Category (OwnedCategory, allCategories)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Categories qualified as Categories
import FinTrack.Service.Database (Database)
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators (Owner)
import FinTrack.Service.Problem (Failure, Problem (..))
import FinTrack.Service.Problem qualified as Problem
import Servant.API (NoContent (..), QueryParam', Required, Strict)

-- | What the routes need.
data Dependencies = Dependencies
  { database :: Database
  , today :: IO Date
  -- ^ the day where the owners live
  , endOf :: Date -> UTCTime
  -- ^ the instant when a day ends there
  , dayOf :: UTCTime -> IO Date
  -- ^ the day of an instant there
  }

-- | The day where the owners live.
currentDay :: Dependencies -> Action Date
currentDay dependencies = liftIO dependencies.today

-- | Runs a change whose answer has a body.
accepted :: IO (Either Refusal a) -> Action a
accepted change = liftIO change >>= (`Action.orRefuse` explain)

-- | Runs a change whose answer has none.
done :: IO (Either Refusal ()) -> Action NoContent
done change = NoContent <$ accepted change

-- | Reads something that must be there.
found :: IO (Maybe a) -> Action a
found reading = liftIO reading >>= (`Action.orElse` Problem.notFound)

-- | Takes what the rules accepted, or tells the fields that they did not.
checked :: Either [Text] a -> Action a
checked result = result `Action.orRefuse` Problem.invalidFields

-- | Tells the caller why a change was refused.
explain :: Refusal -> Failure
explain = \case
  NotFound -> Problem.failure Problem.notFound
  Invalid fields -> Problem.invalidFields fields
  Duplicate -> conflict "duplicate" "The resource already exists"
  AlreadySent -> conflict "already_sent" "The same request was recorded with other values"
  ChangedSince -> conflict "changed_since" "A later change touched the same entries"
  PlanChanged -> conflict "plan_changed" "The plan changed since it was read"
  NothingAhead -> conflict "nothing_ahead" "The plan has no installment ahead"
  MonthClosed -> conflict "month_closed" "The month is closed"
  MonthEmpty -> conflict "month_empty" "The month has no entries"
  ReceiptsFull -> conflict "receipts_full" "There is no room for another receipt"
 where
  conflict code title = Problem.failure Problem{status = 409, code, title}

-- | A route about one month, which the address must tell.
type InMonth = QueryParam' '[Required, Strict] "month" Month

-- | The most entries to review and to record at once. It is years of statements, and still a
-- list that a person can review. More than that belongs to the history.
maximumBatch :: Int
maximumBatch = 5_000

-- | The built-in categories and the ones that the owner created.
everyCategory :: Dependencies -> Owner -> Action [OwnedCategory]
everyCategory dependencies owner = allCategories <$> liftIO (Categories.categories dependencies.database owner)

-- | Takes each selected entry once.
selected :: [UUID] -> Action [UUID]
selected identifiers
  | null identifiers || length identifiers > maximumSelected =
      Action.refuseWith (Problem.invalidFields ["ids"])
  | otherwise = pure (nubOrd identifiers)
 where
  -- Far above the entries of a month, which is what a person selects.
  maximumSelected = 5_000
