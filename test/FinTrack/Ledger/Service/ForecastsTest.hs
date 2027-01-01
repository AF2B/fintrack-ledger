module FinTrack.Ledger.Service.ForecastsTest (scenarios) where

import Data.Aeson (Value (..), object, (.=))
import Data.Foldable (for_)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit ((@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("a forecast counts what is already known", countsWhatIsKnown)
  , ("a forecast starts with every imported entry", startsWithHistory)
  , ("a forecast starts with the money of the accounts", startsWithAccounts)
  , ("an applied entry is not expected again", appliedIsNotExpected)
  , ("a recurring entry is expected in the months that were skipped", skippedMonths)
  , ("a forecast waits for the month that a repeated entry starts in", waitsForTheStart)
  , ("an old backup still tells which months were applied", oldBackup)
  , ("a recurring entry is expected again after the clearing", afterTheClearing)
  , ("upcoming expenses", upcomingExpenses)
  , ("what can be spent today", whatCanBeSpent)
  , ("a simulation compares and records nothing", simulationRecordsNothing)
  , ("a simulation refuses what it does not know", refusedSimulation)
  ]

forecast :: Person -> IO Value
forecast person = jsonOf (get person "/months/forecast")

countsWhatIsKnown :: Scenario
countsWhatIsKnown person = do
  record person (entry "Salário" "outro" "entrada" 100_000 "2025-12-05")
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 30_000 31))
  createPlan person 20_000 2 today
  before <- forecast person
  before ./ "starting_cents" @?= Number 100_000
  each "months" "month" before @?= ["2026-04", "2026-05", "2026-06", "2026-07", "2026-08", "2026-09"]
  each "months" "accumulated_cents" before
    @?= map Number [60_000, 20_000, -10_000, -40_000, -70_000, -100_000]
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  -- To record what was expected changes nothing.
  forecast person >>= (@?= before)
  theirs <- another person >>= forecast
  theirs ./ "months.0.accumulated_cents" @?= Number 0

-- | An imported file is history: it is in the balance that the forecast starts from, whatever
-- its days are.
startsWithHistory :: Scenario
startsWithHistory person = do
  expect 204 $
    archive
      person
      [
        ( "banco.csv"
        , csv "Data;Descrição;Entrada;Saída\n31/03/2026;a;10,00;\n10/04/2026;b;1000,00;\n20/05/2026;c;;1,00\n"
        )
      ]
  record person (entry "d" "outro" "saida" 500 today)
  found <- forecast person
  (found ./ "starting_cents", found ./ "months.0.accumulated_cents")
    @?= (Number 100_900, Number 100_400)

startsWithAccounts :: Scenario
startsWithAccounts person = do
  _ <- createAccount person "Banco" 50_000
  old <- createAccount person "Antiga" 700
  _ <- createCard person "Cartão" 25 5
  record person (entryIn old "saida" 200 "2026-03-02")
  expect 204 (delete person ("/accounts/" <> old))
  found <- forecast person
  found ./ "starting_cents" @?= Number 50_500

-- | Somebody who removed or changed the entry of the month did it on purpose.
appliedIsNotExpected :: Scenario
appliedIsNotExpected person = do
  expect 201 (post person "/recurring" (recurringEntry "Luz" 10_000 20))
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  path <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-04"
  expect 204 (put person path (entry "Luz" "moradia" "saida" 12_345 "2026-04-20"))
  changed <- forecast person
  changed ./ "months.0.summary.expense_cents" @?= Number 12_345
  expect 204 (delete person path)
  record person (entry "x" "outro" "saida" 1 today)
  expect 204 (close person "2026-04")
  expect 201 (post person "/recurring" (recurringEntry "Água" 500 20))
  after <- forecast person
  -- A closed month receives nothing else.
  after ./ "months.0.summary.expense_cents" @?= Number 1
  after ./ "months.1.summary.expense_cents" @?= Number 10_500

skippedMonths :: Scenario
skippedMonths person = do
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 30_000 20))
  before <- forecast person
  _ <- apply person "/recurring" "2026-07"
  forecast person >>= (@?= before)
  apply person "/recurring" "2026-05" >>= (@?= Number 1)
  forecast person >>= (@?= before)

waitsForTheStart :: Scenario
waitsForTheStart person = do
  source <- create person "/transactions" (entry "Curso" "educacao" "saida" 30_000 "2026-06-10")
  expect 201 (post person "/recurring" (recurringEntry "Curso" 30_000 10 `with` ["source" .= source]))
  found <- forecast person
  each "months" "summary" found
    `expensesAre` [0, 0, 30_000, 30_000, 30_000, 30_000]
 where
  expensesAre summaries wanted = map (./ "expense_cents") summaries @?= map Number wanted

-- | A backup made before the months were kept only tells the last one.
oldBackup :: Scenario
oldBackup person = do
  expect 201 (post person "/recurring" (recurringEntry "Luz" 10_000 20))
  _ <- apply person "/recurring" "2026-04"
  _ <- apply person "/recurring" "2026-05"
  path <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-04"
  expect 204 (put person path (entry "Luz" "moradia" "saida" 12_345 "2026-04-20"))
  before <- forecast person
  backup <- jsonOf (get person "/backup")
  let recurring = [one `without` "applied_months" | one <- list (backup ./ "recurring")]
  expect 204 (put person "/backup" (backup `with` ["recurring" .= recurring]))
  forecast person >>= (@?= before)

-- | After everything is cleared, nothing was applied to the month anymore. What is in a closed
-- month was, and stays.
afterTheClearing :: Scenario
afterTheClearing person = do
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 30_000 20))
  _ <- apply person "/recurring" "2026-03"
  expect 204 (close person "2026-03")
  before <- forecast person
  _ <- apply person "/recurring" "2026-04"
  _ <- apply person "/recurring" "2026-05"
  expect 204 (delete person "/transactions")
  forecast person >>= (@?= before)
  before ./ "months.0.summary.expense_cents" @?= Number 30_000
  known <- jsonOf (get person "/recurring")
  known ./ "0.last_month" @?= "2026-03"

upcomingExpenses :: Scenario
upcomingExpenses person = do
  empty <- upcoming
  empty ./ "expenses" @?= Array mempty
  expect 201 (post person "/recurring" (recurringEntry "Luz" 10_000 20))
  expected <- upcoming
  expected ./ "days" @?= Number 7
  each "expenses" "recorded" expected @?= [Bool False]
  _ <- apply person "/recurring" "2026-04"
  recorded <- upcoming
  each "expenses" "recorded" recorded @?= [Bool True]
  each "expenses" "date" recorded @?= ["2026-04-20"]
 where
  upcoming = jsonOf (get person "/transactions/upcoming") :: IO Value

whatCanBeSpent :: Scenario
whatCanBeSpent person = do
  bank <- createAccount person "Banco" 100_000
  card <- createCard person "Cartão" 25 5
  record person (entryIn card "saida" 20_000 "2026-04-02")
  record person (entryIn bank "saida" 5_000 "2026-04-20")
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 30_000 28))
  found <- allowance "?reserved_cents=10000"
  found ./ "cash_cents" @?= Number 100_000
  found ./ "amount_cents" @?= Number 35_000
  (found ./ "until", found ./ "tightest_day") @?= ("2026-05-15", "2026-05-05")
  each "movements" "cause" found @?= ["entry", "entry", "statement"]
  each "movements" "change_cents" found @?= map Number [-5_000, -30_000, -20_000]
  each "movements" "recorded" found @?= map Bool [True, False, True]
  -- To pay before the due day changes nothing.
  expect 204 (post person "/transfers" (transfer bank card 20_000 "2026-04-18"))
  paid <- allowance "?reserved_cents=10000"
  paid ./ "amount_cents" @?= Number 35_000
  each "movements" "cause" paid @?= ["transfer", "entry", "entry"]
  fieldsOf (get person "/transactions/allowance?reserved_cents=-1")
    >>= (@?= (422, ["reserved_cents"]))
  theirs <- another person >>= \other -> jsonOf (get other "/transactions/allowance")
  theirs ./ "amount_cents" @?= Number 0
 where
  allowance query = jsonOf (get person ("/transactions/allowance" <> query)) :: IO Value

simulationRecordsNothing :: Scenario
simulationRecordsNothing person = do
  card <- createCard person "Cartão" 25 5
  record person (entry "Mercado" "mercado" "saida" 30_000 "2026-03-05")
  record person (entry "Mercado" "mercado" "saida" 10_000 today)
  createPlan person 30_000 3 "2026-02-10"
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 5_000 5))
  _ <- apply person "/recurring" "2026-03"
  before <- bodyOf (get person "/backup")
  simulation <-
    jsonOf . post person "/months/simulation" $
      object
        [ "months" .= number 3
        , "purchases"
            .= [ object
                   ["amount_cents" .= number 60_000, "installments" .= number 2, "date" .= today, "account" .= card]
               ]
        ]
  -- Without the plan and the recurring entry.
  simulation ./ "living_cents" @?= Number 30_000
  simulation ./ "current.months.0.summary.expense_cents" @?= Number (10_000 + 10_000 + 20_000 + 5_000)
  simulation ./ "current.months.1.summary.expense_cents" @?= Number (30_000 + 5_000)
  simulation ./ "changed.months.1.summary.expense_cents" @?= Number 65_000
  simulation ./ "changed.negative_month" @?= "2026-04"
  each "cards" "changed_cents" simulation @?= [Number 30_000, Number 30_000]
  bodyOf (get person "/backup") >>= (@?= before)

refusedSimulation :: Scenario
refusedSimulation person =
  for_ refused $ \(fields, wanted) -> expect wanted (post person "/months/simulation" (object fields))
 where
  refused =
    [ ([], 422)
    , (["months" .= number 1, "x" .= number 1], 400)
    ,
      (
        [ "months" .= number 1
        , "recurring" .= [object ["id" .= unknownKey, "amount_cents" .= number 0, "from" .= text "2026-05"]]
        ]
      , 422
      )
    ,
      (
        [ "months" .= number 6
        , "settlements" .= [object ["plan_id" .= unknownKey, "amount_cents" .= number 1]]
        ]
      , 422
      )
    ]
