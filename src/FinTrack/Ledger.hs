-- | The money of a person: entries, accounts, plans and everything that they tell.
module FinTrack.Ledger
  ( program
  )
where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import FinTrack.Ledger.Api (Api, Dependencies (..), api)
import FinTrack.Ledger.Store qualified as Store
import FinTrack.Service (Common (..), commonSettings, start, today)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http (application)
import FinTrack.Service.Program (Program (..), migrate, serve)
import FinTrack.Service.Settings (Settings)
import FinTrack.Service.Settings qualified as Settings

-- | The service as a program.
program
  :: Text
  -- ^ the version
  -> Program
program version =
  Program
    { name = "ledger"
    , summary = "Entries, accounts, cards, installments and history"
    , commands = [serve (answerRequests version), migrate Store.migrations]
    }

data LedgerSettings = LedgerSettings
  { common :: Common
  , database :: Text
  }

settings :: Settings LedgerSettings
settings =
  LedgerSettings
    <$> commonSettings ":8081" "127.0.0.1:9091"
    <*> Settings.required "DATABASE_URL" Database.address

answerRequests :: Text -> IO ()
answerRequests version = do
  chosen <- Settings.load settings
  Database.withDatabase chosen.database $ \database ->
    start version timeLimit chosen.common $ \service ->
      pure
        (application service (Proxy @Api) (api Dependencies{database, today = today chosen.common.zone}))
 where
  timeLimit = 30
