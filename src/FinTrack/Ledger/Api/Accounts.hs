-- | The routes of the accounts, the statements of the cards and the transfers.
module FinTrack.Ledger.Api.Accounts
  ( AccountRoutes
  , accountRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.List (find)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Account
  ( Account (..)
  , AccountBalance (..)
  , Details (..)
  , Transfer
  , TransferDraft
  , checkTransfer
  )
import FinTrack.Ledger.Account qualified as Account
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Card (Card, Statement, chargeOf, statementEntries, statements, window)
import FinTrack.Ledger.Entry (Transaction (..))
import FinTrack.Ledger.Month (Found)
import FinTrack.Ledger.Store.Accounts qualified as Accounts
import FinTrack.Ledger.Store.Entries qualified as Entries
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Action qualified as Action
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Problem qualified as Problem
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | Accounts, credit cards and the money that moves between them.
data AccountRoutes mode = AccountRoutes
  { list :: mode :- "accounts" :> Get '[JSON] [AccountBalance]
  , create :: mode :- "accounts" :> JsonBody 1 Details :> PostCreated '[JSON] Account
  , update :: mode :- "accounts" :> Id :> JsonBody 1 Details :> PutNoContent
  , remove :: mode :- "accounts" :> Id :> DeleteNoContent
  , cardStatements :: mode :- "accounts" :> Id :> "statements" :> Get '[JSON] [Statement]
  , statement :: mode :- "accounts" :> Id :> "statements" :> Capture "closing" Date :> Get '[JSON] Found
  , transfers :: mode :- "transfers" :> Get '[JSON] [Transfer]
  , createTransfer :: mode :- "transfers" :> RequestKey :> JsonBody 1 TransferDraft :> PostNoContent
  , updateTransfer :: mode :- "transfers" :> Id :> JsonBody 1 TransferDraft :> PutNoContent
  , deleteTransfer :: mode :- "transfers" :> Id :> DeleteNoContent
  }
  deriving stock (Generic)

-- | Answers the routes of the accounts.
accountRoutes :: Dependencies -> Owner -> AccountRoutes (AsServerT Action)
accountRoutes dependencies owner =
  AccountRoutes
    { list = currentDay dependencies >>= liftIO . Accounts.accounts database owner
    , create = \draft -> do
        details <- checked (Account.check draft)
        accepted (Accounts.create database owner details)
    , update = \identifier draft -> do
        details <- checked (Account.check draft)
        done (Accounts.update database owner identifier details)
    , remove = done . Accounts.remove database owner
    , cardStatements = \identifier -> do
        today <- currentDay dependencies
        chosen <- accountOf today identifier
        case chosen.account.details.card of
          Nothing -> pure []
          Just card -> statementsOf today chosen card <$> entriesOf identifier (window card today)
    , statement = \identifier closing -> do
        today <- currentDay dependencies
        chosen <- accountOf today identifier
        card <- chosen.account.details.card `Action.orElse` Problem.notFound
        entries <- entriesOf identifier (monthsOfStatement closing)
        statementEntries card closing entries `Action.orRefuse` explain
    , transfers = liftIO (Accounts.latestTransfers database owner listedTransfers)
    , createTransfer = \request draft -> do
        details <- checked (checkTransfer draft)
        done (Accounts.createTransfer database owner request details)
    , updateTransfer = \identifier draft -> do
        details <- checked (checkTransfer draft)
        done (Accounts.updateTransfer database owner identifier details)
    , deleteTransfer = done . Accounts.deleteTransfer database owner
    }
 where
  database = dependencies.database
  listedTransfers = 100
  entriesOf :: UUID -> (Month, Month) -> Action [Transaction]
  entriesOf identifier = liftIO . Entries.ofAccounts database owner [identifier]
  accountOf today identifier = do
    accounts <- liftIO (Accounts.accounts database owner today)
    find ((== identifier) . (.account.identifier)) accounts `Action.orElse` Problem.notFound

statementsOf :: Date -> AccountBalance -> Card -> [Transaction] -> [Statement]
statementsOf today chosen card entries = statements card today chosen.position (map (chargeOf . (.entry)) entries)

-- | A statement has the entries of the month when it closes and of the one before.
monthsOfStatement :: Date -> (Month, Month)
monthsOfStatement closing = (Calendar.addMonths (-1) month, month)
 where
  month = Calendar.monthOf closing
