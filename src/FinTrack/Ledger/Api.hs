-- | The routes of the service and what answers each one.
module FinTrack.Ledger.Api
  ( Api
  , Dependencies (..)
  , api
  )
where

import Control.Monad.IO.Class (liftIO)
import FinTrack.Ledger.Api.Accounts (AccountRoutes, accountRoutes)
import FinTrack.Ledger.Api.Attachments (AttachmentRoutes, attachmentRoutes)
import FinTrack.Ledger.Api.Categories (CategoryRoutes, categoryRoutes)
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Api.Entries (EntryRoutes, entryRoutes)
import FinTrack.Ledger.Api.Files (FileRoutes, fileRoutes)
import FinTrack.Ledger.Api.Forecasts (ForecastRoutes, forecastRoutes)
import FinTrack.Ledger.Api.Journal (JournalRoutes, journalRoutes)
import FinTrack.Ledger.Api.Plans (PlanRoutes, planRoutes)
import FinTrack.Ledger.Backup (Backup)
import FinTrack.Ledger.Backup qualified as Backup
import FinTrack.Ledger.Store.Backup qualified as Store
import FinTrack.Service.Database (Keeping (..))
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http (Health, health)
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Combinators
import GHC.Generics (Generic)
import Servant.API
import Servant.Server (ServerT)
import Servant.Server.Generic (AsServerT)

-- | Everything that the service answers.
type Api =
  Health
    :<|> Owned
      :> ( NamedRoutes EntryRoutes
             :<|> NamedRoutes JournalRoutes
             :<|> NamedRoutes AttachmentRoutes
             :<|> NamedRoutes CategoryRoutes
             :<|> NamedRoutes AccountRoutes
             :<|> NamedRoutes PlanRoutes
             :<|> NamedRoutes ForecastRoutes
             :<|> NamedRoutes FileRoutes
             :<|> NamedRoutes BackupRoutes
         )

data BackupRoutes mode = BackupRoutes
  { take :: mode :- "backup" :> Get '[JSON] Backup
  , restore :: mode :- "backup" :> QueryParam "dry_run" Bool :> JsonBody 64 Backup.Draft :> PutNoContent
  }
  deriving stock (Generic)

-- | Answers every route.
api :: Dependencies -> ServerT Api Action
api dependencies =
  health (Just (Database.answers dependencies.database))
    :<|> \owner ->
      entryRoutes dependencies owner
        :<|> journalRoutes dependencies owner
        :<|> attachmentRoutes dependencies owner
        :<|> categoryRoutes dependencies owner
        :<|> accountRoutes dependencies owner
        :<|> planRoutes dependencies owner
        :<|> forecastRoutes dependencies owner
        :<|> fileRoutes dependencies owner
        :<|> backupRoutes dependencies owner

backupRoutes :: Dependencies -> Owner -> BackupRoutes (AsServerT Action)
backupRoutes dependencies owner =
  BackupRoutes
    { take = liftIO (Store.backup dependencies.database owner)
    , restore = \isTrial draft -> do
        today <- currentDay dependencies
        backup <- checked (Backup.check today draft)
        done (Store.restore (keeping isTrial) dependencies.database owner backup)
    }
 where
  keeping isTrial = if isTrial == Just True then OnlyTry else Keep
