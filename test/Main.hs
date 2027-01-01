-- | Checks the rules of the ledger, its files and the whole service.
module Main (main) where

import FinTrack.Ledger.AllowanceTest qualified as Allowance
import FinTrack.Ledger.BackupTest qualified as Backup
import FinTrack.Ledger.CardTest qualified as Card
import FinTrack.Ledger.EntryTest qualified as Entry
import FinTrack.Ledger.ForecastTest qualified as Forecast
import FinTrack.Ledger.InflationTest qualified as Inflation
import FinTrack.Ledger.JournalTest qualified as Journal
import FinTrack.Ledger.MonthTest qualified as Month
import FinTrack.Ledger.PlanTest qualified as Plan
import FinTrack.Ledger.PriceTest qualified as Price
import FinTrack.Ledger.ReviewTest qualified as Review
import FinTrack.Ledger.ServiceTest qualified as Service
import FinTrack.Ledger.ShoppingTest qualified as Shopping
import FinTrack.Ledger.SpreadsheetTest qualified as Spreadsheet
import FinTrack.Ledger.Store (migrations)
import FinTrack.Service.Testing (withTestDatabase)
import Test.Tasty (defaultMain, testGroup)

main :: IO ()
main = withTestDatabase migrations Service.tests $ \service ->
  defaultMain . testGroup "ledger" $
    [ Entry.tests
    , Month.tests
    , Journal.tests
    , Plan.tests
    , Card.tests
    , Forecast.tests
    , Allowance.tests
    , Price.tests
    , Inflation.tests
    , Shopping.tests
    , Review.tests
    , Backup.tests
    , Spreadsheet.tests
    , service
    ]
