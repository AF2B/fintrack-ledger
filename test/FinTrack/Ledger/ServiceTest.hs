module FinTrack.Ledger.ServiceTest (tests) where

import Data.Proxy (Proxy (..))
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Api (Api, Dependencies (..), api)
import FinTrack.Ledger.Service.AccountsTest qualified as Accounts
import FinTrack.Ledger.Service.AttachmentsTest qualified as Attachments
import FinTrack.Ledger.Service.EntriesTest qualified as Entries
import FinTrack.Ledger.Service.FilesTest qualified as Files
import FinTrack.Ledger.Service.ForecastsTest qualified as Forecasts
import FinTrack.Ledger.Service.PlansTest qualified as Plans
import FinTrack.Ledger.Service.World (Scenario, today)
import FinTrack.Service.Database (Database)
import FinTrack.Service.Http (application)
import FinTrack.Service.Testing
import Network.Wai (Application)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

-- | Every test is about somebody new, so that they can run together.
tests :: Database -> IO TestTree
tests database = do
  service <- quietService
  day <- maybe (fail "the day of the tests") pure (Calendar.parseDate today)
  let whole = application service (Proxy @Api) (api Dependencies{database, today = pure day})
  pure . testGroup "service" $
    map
      (uncurry (group whole))
      [ ("entries", Entries.scenarios)
      , ("plans and recurring entries", Plans.scenarios)
      , ("accounts", Accounts.scenarios)
      , ("what is ahead", Forecasts.scenarios)
      , ("files", Files.scenarios)
      , ("receipts and coupons", Attachments.scenarios)
      ]

group :: Application -> String -> [(String, Scenario)] -> TestTree
group whole name scenarios =
  testGroup name [testCase one (newPerson whole >>= scenario) | (one, scenario) <- scenarios]
