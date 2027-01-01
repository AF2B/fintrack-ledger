-- | The routes that go back in time.
module FinTrack.Ledger.Api.Journal
  ( JournalRoutes
  , journalRoutes
  )
where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import FinTrack.Calendar (Date)
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Journal (Comparison, Journal, compareInstants, pageOf)
import FinTrack.Ledger.Store.Journal (Instants (..))
import FinTrack.Ledger.Store.Journal qualified as Store
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | What a person did, and how a month was.
data JournalRoutes mode = JournalRoutes
  { actions
      :: mode :- "transactions" :> "journal" :> QueryParam "before" Int :> Get '[JSON] Journal
  , month
      :: mode
        :- "transactions"
          :> "journal"
          :> "month"
          :> InMonth
          :> QueryParam' '[Required, Strict] "on" Date
          :> QueryParam "until" Date
          :> Get '[JSON] Comparison
  , undo :: mode :- "transactions" :> "journal" :> Id :> "undo" :> PostNoContent
  }
  deriving stock (Generic)

-- | Answers the routes that go back in time.
journalRoutes :: Dependencies -> Owner -> JournalRoutes (AsServerT Action)
journalRoutes dependencies owner =
  JournalRoutes
    { actions = \before -> do
        since <- firstDay
        pageOf pageSize since <$> liftIO (Store.actions database owner before (pageSize + 1))
    , month = \month on until' -> do
        since <- firstDay
        when (on < since) (refuseField "on")
        when (maybe False (< on) until') (refuseField "until")
        found <-
          liftIO (Store.instants database owner month (dependencies.endOf on) (dependencies.endOf <$> until'))
        pure (compareInstants since month found.current found.first found.second)
    , undo = done . Store.undo database owner
    }
 where
  database = dependencies.database
  firstDay = liftIO (Store.knownSince database owner >>= dependencies.dayOf)
  refuseField field = Action.refuseWith (Problem.invalidFields [field])
  pageSize = 30
