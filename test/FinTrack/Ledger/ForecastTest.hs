module FinTrack.Ledger.ForecastTest (tests) where

import Data.Aeson (Result (..), Value, fromJSON, object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Account (Account (..), AccountBalance (..), Details (..))
import FinTrack.Ledger.Card (Card (..), Position (..))
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..), inAccount)
import FinTrack.Ledger.Entry qualified as Transaction (Transaction (..))
import FinTrack.Ledger.Forecast
import FinTrack.Ledger.Recurring (Recurring (..), entryIn, summarize)
import FinTrack.Ledger.Recurring qualified as Details (Details (..))
import FinTrack.Ledger.Recurring qualified as Recurring
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Scenario (Scenario (..), unchanged)
import FinTrack.Ledger.Scenario qualified as Scenario (Scenario (..), check)
import FinTrack.Ledger.Simulation
  ( CardOutlook (..)
  , Known (..)
  , Outlook (..)
  , Simulation (..)
  , simulate
  )
import FinTrack.Ledger.Simulation qualified as Known (Known (..))
import FinTrack.Ledger.Summary (Summary (..))
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import Hedgehog (Property, annotateShow, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "what is ahead"
    [ testGroup
        "recurring entries"
        [ testCase "the day fits short months" $ do
            (entryIn (month "2026-02") rent.details).date @?= date "2026-02-28"
            (entryIn (month "2026-04") rent.details).date @?= date "2026-04-30"
        , testCase "the summary" $ do
            let whole = summarize [rent, rent, repeats 3 "Salário" Income 600 5]
            (whole.income, whole.expense, whole.balance) @?= (cents 600, cents 200, cents 400)
        ]
    , testCase "upcoming expenses cross the month" upcomingExpenses
    , testCase "a recorded entry counts once, whatever its account" $ do
        let inBank = inAccountOf (key 9) rent
            known = [recorded (entryIn (month "2026-04") rent.details)]
        expenseOfFirst (forecast Money.zero (month "2026-04") known [inBank]) @?= [cents 100]
    , testCase "the same fee of two banks counts twice" $ do
        let one = inAccountOf (key 8) rent
            other = inAccountOf (key 9) rent
            known = [recorded (entryIn (month "2026-04") one.details)]
        expenseOfFirst (forecast Money.zero (month "2026-04") known [one, other]) @?= [cents 200]
    , testGroup "scenarios" (map changeCase changes)
    , testCase "a settled sale is money that comes in" $ do
        let sold =
              household
                { Known.transactions = [one{Transaction.entry = comingIn one.entry} | one <- household.transactions]
                }
        differencesOf sold (object ["months" .= (1 :: Int), "settlements" .= [settlement]])
          >>= (@?= [cents 15])
    , testCase "a simulation tells when the money ends" endOfTheMoney
    , testCase "what was already spent in the month is not spent again" livingCost
    , testCase "a purchase on a card makes its statements larger" cardPurchase
    , testCase "a scenario refers to what exists" $
        mapM_
          ( \(change, wanted) -> do
              scenario <- scenarioOf (object ["months" .= (1 :: Int), change])
              fmap (.living) (simulate today household scenario) @?= Left [wanted]
          )
          [
            ( "purchases"
                .= [object ["amount_cents" .= once, "installments" .= once, "date" .= today, "account" .= key 99]]
            , "purchases[0]"
            )
          , ("recurring" .= [object ["id" .= key 99, "from" .= current]], "recurring[0]")
          , ("settlements" .= [object ["plan_id" .= key 99, "amount_cents" .= once]], "settlements[0]")
          ]
    , testCase "an invalid scenario names every problem" $
        fmap (.months) (checkScenario invalidScenario)
          @?= Left
            [ "months"
            , "living_cents"
            , "purchases[1]"
            , "purchases[2]"
            , "monthly[0]"
            , "monthly[1]"
            , "recurring[0]"
            , "settlements[0]"
            ]
    , testCase "a simulation starts from the forecast" $ do
        let scenario = (unchanged forecastMonths){Scenario.living = Just Money.zero}
        simulation <- accepted (simulate today household scenario)
        simulation.current.forecast
          @?= forecast household.starting current household.transactions household.recurring
        simulation.changed @?= simulation.current
    , testProperty "a purchase costs its price" purchaseCostsItsPrice
    ]
 where
  once = 1 :: Int
  settlement = object ["plan_id" .= planKey, "amount_cents" .= (15 :: Int)]
  changeCase (name, scenario, wanted) =
    testCase
      name
      (differencesOf household (object ("months" .= length wanted : scenario)) >>= (@?= map cents wanted))
  changes =
    [ ("nothing", [], [0, 0, 0, 0])
    ,
      ( "a purchase at once"
      ,
        [ "purchases"
            .= [object ["amount_cents" .= (100 :: Int), "installments" .= once, "date" .= date "2026-05-03"]]
        ]
      , [0, -100, 0, 0]
      )
    ,
      ( "a purchase in installments"
      ,
        [ "purchases"
            .= [object ["amount_cents" .= (100 :: Int), "installments" .= (3 :: Int), "date" .= today]]
        ]
      , [-33, -33, -34, 0]
      )
    ,
      ( "a new expense for some months"
      ,
        [ "monthly"
            .= [object ["direction" .= Expense, "amount_cents" .= (50 :: Int), "from" .= may, "until" .= june]]
        ]
      , [0, -50, -50, 0]
      )
    ,
      ( "a new income without an end"
      , ["monthly" .= [object ["direction" .= Income, "amount_cents" .= (50 :: Int), "from" .= june]]]
      , [0, 0, 50, 50]
      )
    , ("a raise", ["recurring" .= [raise]], [0, 100, 100, 100])
    ,
      ( "a raise, and then no salary"
      , ["recurring" .= [object ["id" .= salaryKey, "from" .= june], raise]]
      , [0, 100, -500, -500]
      )
    , ("a plan settled with a discount", ["settlements" .= [settlement]], [-15, 10, 10, 0])
    ]
  raise = object ["id" .= salaryKey, "amount_cents" .= (600 :: Int), "from" .= may]
  may = month "2026-05"
  june = month "2026-06"
  invalidScenario =
    object
      [ "months" .= (25 :: Int)
      , "living_cents" .= (-1 :: Int)
      , "purchases"
          .= [ object ["amount_cents" .= once, "installments" .= once, "date" .= today]
             , object ["amount_cents" .= once, "installments" .= (2 :: Int), "date" .= today]
             , object ["amount_cents" .= once, "installments" .= once, "date" .= date "2026-03-31"]
             ]
      , "monthly"
          .= [ object ["amount_cents" .= once, "from" .= current]
             , object
                 ["direction" .= Income, "amount_cents" .= once, "from" .= current, "until" .= month "2026-03"]
             ]
      , "recurring" .= [object ["amount_cents" .= once]]
      , "settlements" .= [object []]
      ]

today :: Calendar.Date
today = date "2026-04-10"

current :: Calendar.Month
current = Calendar.monthOf today

salaryKey, planKey :: UUID
salaryKey = key 50
planKey = key 60

-- | Has a salary of 500, and three installments of 10 left to pay, the first in this month.
household :: Known
household =
  Known
    { starting = cents 1_000
    , transactions =
        [ ( recordedAs
              (key (fromIntegral number))
              (onDay (Calendar.addMonthsToDate (number - 1) today) (spent "Curso" "outro" 10 "2026-04-10"))
          )
            { installment = Just Installment{plan = planKey, number, count = 3}
            }
        | number <- [1 .. 3]
        ]
    , recurring = [repeats 50 "Salário" Income 500 31]
    , living = Map.singleton (month "2026-03") (cents 100)
    , accounts = []
    , cardEntries = []
    }

nobody :: Known
nobody = household{starting = Money.zero, transactions = [], recurring = [], living = Map.empty}

repeats :: Word64 -> Text -> Direction -> Integer -> Int -> Recurring
repeats identifier description direction amount day =
  Recurring
    { identifier = key identifier
    , details =
        Recurring.Details
          { description
          , category = category "outro"
          , direction
          , amount = cents amount
          , note = ""
          , account = Nothing
          , day
          }
    , lastMonth = Nothing
    , applied = []
    , first = Nothing
    }

rent :: Recurring
rent = repeats 1 "Aluguel" Expense 100 31

inAccountOf :: UUID -> Recurring -> Recurring
inAccountOf account one =
  Recurring
    { identifier = one.identifier
    , details = one.details{Details.account = Just account}
    , lastMonth = one.lastMonth
    , applied = one.applied
    , first = one.first
    }

expenseOfFirst :: Forecast -> [Cents]
expenseOfFirst found = map (.summary.expense) (take 1 found.months)

upcomingExpenses :: IO ()
upcomingExpenses =
  map
    (\one -> (one.entry.date, one.entry.description, one.isRecorded))
    (upcoming day [recorded known{note = "changed"}] recurring [])
    @?= [ (date "2026-01-28", "today", False)
        , (date "2026-01-31", "already recorded", True)
        , (date "2026-02-04", "last of the window", False)
        ]
 where
  day = date "2026-01-28"
  known = entryIn (month "2026-01") (repeats 6 "already recorded" Expense 1 31).details
  recurring =
    [ repeats 1 "last of the window" Expense 1 4
    , repeats 2 "after it" Expense 1 5
    , repeats 3 "today" Expense 1 28
    , repeats 4 "yesterday" Expense 1 27
    , repeats 5 "income" Income 1 30
    , repeats 6 "already recorded" Expense 1 31
    ]

checkScenario :: Value -> Either [Text] Scenario
checkScenario value = case fromJSON value of
  Error problem -> error problem
  Success draft -> Scenario.check today draft

scenarioOf :: Value -> IO Scenario
scenarioOf = accepted . checkScenario

accepted :: Either [Text] a -> IO a
accepted = either (assertFailure . show) pure

-- | What each month has more or less than before.
differencesOf :: Known -> Value -> IO [Cents]
differencesOf known value = do
  scenario <- scenarioOf value
  simulation <- accepted (simulate today known scenario)
  let balances outlook = map (.summary.balance) outlook.forecast.months
  pure (zipWith Money.subtract (balances simulation.current) (balances simulation.changed))

endOfTheMoney :: IO ()
endOfTheMoney = do
  scenario <-
    scenarioOf
      ( object
          [ "months" .= (4 :: Int)
          , "monthly" .= [object ["direction" .= Expense, "amount_cents" .= (100 :: Int), "from" .= current]]
          ]
      )
  simulation <- accepted (simulate today nobody{Known.starting = cents 250} scenario)
  (simulation.current.negative, simulation.current.lowest) @?= (Nothing, cents 250)
  (simulation.changed.negative, simulation.changed.lowest, simulation.changed.average)
    @?= (Just (month "2026-06"), cents (-150), cents (-100))

livingCost :: IO ()
livingCost = do
  let spentIn = [(month "2026-02", cents 100), (month "2026-03", cents 301), (current, cents 50)]
      known = nobody{Known.living = Map.fromList spentIn}
      expenses simulation = map (.summary.expense) simulation.current.forecast.months
  usual <- accepted (simulate today known (unchanged 2))
  usual.living @?= cents 200
  expenses usual @?= [cents 150, cents 200]
  chosen <- accepted (simulate today known (unchanged 2){Scenario.living = Just (cents 30)})
  expenses chosen @?= [cents 0, cents 30]

cardPurchase :: IO ()
cardPurchase = do
  scenario <-
    scenarioOf
      ( object
          [ "months" .= (1 :: Int)
          , "purchases"
              .= [ object
                     ["amount_cents" .= (100 :: Int), "installments" .= (2 :: Int), "date" .= today, "account" .= key 7]
                 , object ["amount_cents" .= (900 :: Int), "installments" .= (1 :: Int), "date" .= today]
                 ]
          ]
      )
  simulation <- accepted (simulate today known scenario)
  simulation.cards
    @?= [ CardOutlook
            { account = key 7
            , name = "Cartão"
            , dueOn = date "2026-05-05"
            , current = cents 70
            , changed = cents 120
            }
        , CardOutlook
            { account = key 7
            , name = "Cartão"
            , dueOn = date "2026-06-05"
            , current = cents 0
            , changed = cents 50
            }
        ]
 where
  card =
    Account
      { identifier = key 7
      , details =
          Details{name = "Cartão", initial = Money.zero, card = Just Card{closingDay = 25, dueDay = 5}}
      , isRemoved = False
      }
  known =
    nobody
      { accounts =
          [AccountBalance{account = card, position = Position{balance = Money.zero, scheduled = Money.zero}}]
      , cardEntries = [recorded (inAccount (Just (key 7)) (spent "Livro" "outro" 70 "2026-04-10"))]
      }

-- | Whatever is bought, the money that leaves is its price: no installment is lost, and the
-- rest of the balance does not move.
purchaseCostsItsPrice :: Property
purchaseCostsItsPrice = property $ do
  price <- forAll (Gen.integral (Range.exponential 24 1_000_000_000))
  installments <- forAll (Gen.int (Range.linear 1 20))
  day <- forAll (Gen.element (onDays 60 today))
  let purchase = object ["amount_cents" .= price, "installments" .= installments, "date" .= day]
      result = do
        scenario <- checkScenario (object ["months" .= (24 :: Int), "purchases" .= [purchase]])
        simulate today household scenario
  case result of
    Left problems -> annotateShow problems >> failure
    Right simulation -> do
      let final outlook = Money.total (map (.summary.balance) outlook.forecast.months)
      Money.subtract (final simulation.changed) (final simulation.current) === cents price
