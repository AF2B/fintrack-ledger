-- | The routes of what repeats: installment plans and recurring entries.
module FinTrack.Ledger.Api.Plans
  ( PlanRoutes
  , planRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Plan (openPlans)
import FinTrack.Ledger.Plan qualified as Plan
import FinTrack.Ledger.Recurring (Recurring, summarize)
import FinTrack.Ledger.Recurring qualified as Recurring
import FinTrack.Ledger.Request (NewPlan (..), NewRecurring (..))
import FinTrack.Ledger.Store.Plans qualified as Plans
import FinTrack.Ledger.Store.Recurring qualified as Store
import FinTrack.Ledger.Summary (Summary)
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Combinators
import GHC.Generics (Generic)
import Servant.API hiding (Summary)
import Servant.Server.Generic (AsServerT)

-- | Installment plans, and the entries that repeat every month.
data PlanRoutes mode = PlanRoutes
  { plans :: mode :- "installment-plans" :> Get '[JSON] Plan.Plans
  , createPlan
      :: mode :- "installment-plans" :> RequestKey :> JsonBody 1 NewPlan :> PostCreated '[JSON] NoContent
  , deletePlan :: mode :- "installment-plans" :> Id :> DeleteNoContent
  , settle :: mode :- "installment-plans" :> Id :> "settle" :> PostNoContent
  , anticipate
      :: mode :- "installment-plans" :> Id :> "anticipate" :> QueryParam "remaining" Int :> PostNoContent
  , recurring :: mode :- "recurring" :> Get '[JSON] [Recurring]
  , summary :: mode :- "recurring" :> "summary" :> Get '[JSON] Summary
  , createRecurring :: mode :- "recurring" :> JsonBody 1 NewRecurring :> PostCreated '[JSON] Recurring
  , updateRecurring :: mode :- "recurring" :> Id :> JsonBody 1 Recurring.Draft :> PutNoContent
  , deleteRecurring :: mode :- "recurring" :> Id :> DeleteNoContent
  , applyAll :: mode :- "recurring" :> "apply" :> InMonth :> Post '[JSON] Value
  , applyOne :: mode :- "recurring" :> Id :> "apply" :> InMonth :> Post '[JSON] Value
  }
  deriving stock (Generic)

-- | Answers the routes of plans and recurring entries.
planRoutes :: Dependencies -> Owner -> PlanRoutes (AsServerT Action)
planRoutes dependencies owner =
  PlanRoutes
    { plans = openPlans <$> today <*> liftIO (Plans.installments database owner)
    , createPlan = \request plan -> do
        whole <- checked (Entry.check plan.entry)
        installments <- checked (Plan.installments plan.installments whole)
        done (Plans.create database owner request installments)
    , deletePlan = done . Plans.delete database owner
    , settle = \plan -> today >>= done . Plans.settle database owner plan
    , anticipate = \plan seenAhead -> today >>= done . Plans.anticipate database owner plan seenAhead
    , recurring = liftIO (Store.recurring database owner)
    , summary = summarize <$> liftIO (Store.recurring database owner)
    , createRecurring = \new -> do
        details <- checkedRecurring new.details
        accepted (Store.create database owner details new.source)
    , updateRecurring = \identifier draft -> do
        details <- checkedRecurring draft
        done (Store.update database owner identifier details)
    , deleteRecurring = done . Store.delete database owner
    , applyAll = \month -> created (Store.apply database owner month Nothing)
    , applyOne = \identifier month -> created (Store.apply database owner month (Just identifier))
    }
 where
  database = dependencies.database
  today = currentDay dependencies
  checkedRecurring draft = today >>= \day -> checked (Recurring.check day draft)
  created change = (\count -> object ["created" .= count]) <$> accepted change
