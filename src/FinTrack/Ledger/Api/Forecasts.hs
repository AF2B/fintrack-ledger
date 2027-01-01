-- | The routes that look ahead: the next days, the next months and what would change them.
module FinTrack.Ledger.Api.Forecasts
  ( ForecastRoutes
  , forecastRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, object, (.=))
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Text (Text)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Account (Account (..), AccountBalance (..), statementCard)
import FinTrack.Ledger.Allowance (Allowance, allow, lastDay)
import FinTrack.Ledger.Allowance qualified as Allowance (Known (..))
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Card (windowOfAnyCard)
import FinTrack.Ledger.Entry (Transaction)
import FinTrack.Ledger.Forecast
  ( Forecast
  , forecast
  , forecastMonths
  , upcoming
  , upcomingDays
  , upcomingEnd
  , upcomingStatements
  )
import FinTrack.Ledger.Scenario (Scenario (..))
import FinTrack.Ledger.Scenario qualified as Scenario
import FinTrack.Ledger.Simulation (Known (..), Simulation, livingMonths, simulate)
import FinTrack.Ledger.Store.Accounts qualified as Accounts
import FinTrack.Ledger.Store.Entries qualified as Entries
import FinTrack.Ledger.Store.Recurring qualified as Recurring
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Combinators
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | What is still to come.
data ForecastRoutes mode = ForecastRoutes
  { months :: mode :- "months" :> "forecast" :> Get '[JSON] Forecast
  , simulation
      :: mode :- "months" :> "simulation" :> JsonBody 1 Scenario.Draft :> Post '[JSON] Simulation
  -- ^ records nothing: it is a POST because of the size of a scenario
  , nextDays :: mode :- "transactions" :> "upcoming" :> Get '[JSON] Value
  , allowance
      :: mode
        :- "transactions" :> "allowance" :> QueryParam "reserved_cents" Int64 :> Get '[JSON] Allowance
  }
  deriving stock (Generic)

-- | Answers the routes that look ahead.
forecastRoutes :: Dependencies -> Owner -> ForecastRoutes (AsServerT Action)
forecastRoutes dependencies owner =
  ForecastRoutes
    { months = do
        first <- Calendar.monthOf <$> currentDay dependencies
        liftIO $
          (`forecast` first)
            <$> Entries.balanceBefore database owner first
            <*> Entries.ofMonths database owner first (Calendar.addMonths (forecastMonths - 1) first)
            <*> Recurring.recurring database owner
    , simulation = \draft -> do
        today <- currentDay dependencies
        scenario <- checked (Scenario.check today draft)
        known <- liftIO (knownBy dependencies owner today scenario.months)
        checked (simulate today known scenario)
    , nextDays = do
        today <- currentDay dependencies
        liftIO (upcomingView dependencies owner today)
    , allowance = \reserved -> do
        today <- currentDay dependencies
        wanted <- checked (reservedAmount (maybe Money.zero (Money.cents . toInteger) reserved))
        allow today <$> liftIO (aheadOf dependencies owner today wanted)
    }
 where
  database = dependencies.database

-- | Reads what a simulation starts from.
knownBy
  :: Dependencies
  -> Owner
  -> Date
  -- ^ today
  -> Int
  -- ^ how many months to simulate
  -> IO Known
knownBy dependencies owner today months = do
  starting <- Entries.balanceBefore database owner current
  transactions <- Entries.ofMonths database owner current (Calendar.addMonths (months - 1) current)
  recurring <- Recurring.recurring database owner
  living <- Entries.livingCost database owner (Calendar.addMonths (-livingMonths) current) current
  accounts <- Accounts.accounts database owner today
  cardEntries <- entriesOfCards dependencies owner today accounts
  pure Known{starting, transactions, recurring, living, accounts, cardEntries}
 where
  database = dependencies.database
  current = Calendar.monthOf today

-- | What is due in the next days.
upcomingView
  :: Dependencies
  -> Owner
  -> Date
  -- ^ today
  -> IO Value
upcomingView dependencies owner today = do
  transactions <-
    Entries.ofMonths database owner (Calendar.monthOf today) (Calendar.monthOf (upcomingEnd today))
  recurring <- Recurring.recurring database owner
  balances <- Accounts.accounts database owner today
  purchases <- entriesOfCards dependencies owner today balances
  pure $
    object
      [ "days" .= upcomingDays
      , "expenses" .= upcoming today transactions recurring (map (.account) balances)
      , "statements" .= upcomingStatements today balances purchases
      ]
 where
  database = dependencies.database

-- | Accepts what a person puts aside.
reservedAmount :: Cents -> Either [Text] Cents
reservedAmount amount
  | amount >= Money.zero && amount <= Money.maximumAmount = Right amount
  | otherwise = Left ["reserved_cents"]

-- | Reads what the next days have.
aheadOf
  :: Dependencies
  -> Owner
  -> Date
  -- ^ today
  -> Cents
  -- ^ what to put aside
  -> IO Allowance.Known
aheadOf dependencies owner today reserved = do
  starting <- Entries.balanceBefore database owner current
  transactions <- Entries.ofMonths database owner current (Calendar.monthOf end)
  recurring <- Recurring.recurring database owner
  accounts <- Accounts.accounts database owner today
  cardEntries <- entriesOfCards dependencies owner today accounts
  transfers <- Accounts.transfersBetween database owner today end
  pure
    Allowance.Known{starting, transactions, recurring, accounts, cardEntries, transfers, reserved}
 where
  database = dependencies.database
  current = Calendar.monthOf today
  end = lastDay today

-- | Reads what the statements of every credit card are made of. Most people have no card, and
-- then nothing is read.
entriesOfCards
  :: Dependencies
  -> Owner
  -> Date
  -- ^ today
  -> [AccountBalance]
  -> IO [Transaction]
entriesOfCards dependencies owner today balances = case cards of
  [] -> pure []
  _ : _ -> Entries.ofAccounts dependencies.database owner cards (windowOfAnyCard today)
 where
  cards = [one.account.identifier | one <- balances, isJust (statementCard one.account)]
