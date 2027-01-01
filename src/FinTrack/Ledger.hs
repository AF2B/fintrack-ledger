-- | The money of a person: entries, accounts, plans and everything that they tell.
module FinTrack.Ledger
  ( program
  )
where

import Data.Proxy (Proxy (..))
import Data.Text (Text)
import Data.Time.Calendar (addDays)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (LocalTime (..), midnight)
import Data.Time.Zones (TZ, localTimeToUTCTZ, utcToLocalTimeTZ)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Api (Api, Dependencies (..), api)
import FinTrack.Ledger.Store qualified as Store
import FinTrack.Service (Common (..), commonSettings, start, today)
import FinTrack.Service.Database (Database)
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
      pure (application service (Proxy @Api) (api (dependenciesOf database chosen.common.zone)))
 where
  timeLimit = 30

-- | What the routes need, for owners that live in a time zone.
dependenciesOf :: Database -> TZ -> Dependencies
dependenciesOf database zone =
  Dependencies
    { database
    , today = today zone
    , endOf = \day -> localTimeToUTCTZ zone (LocalTime (addDays 1 (Calendar.toDay day)) midnight)
    , dayOf = dayIn zone
    }

-- | The day of an instant. A year that no calendar accepts is a broken clock.
dayIn :: TZ -> UTCTime -> IO Date
dayIn zone =
  maybe (fail "the clock of the database is wrong") pure
    . Calendar.dateOf
    . localDay
    . utcToLocalTimeTZ zone
