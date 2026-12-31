module FinTrack.Ledger.Service.PlansTest (scenarios) where

import Data.Aeson (Value (..), encode, (.=))
import Data.Foldable (for_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit ((@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("a plan is anticipated and settled", lifeOfAPlan)
  , ("a plan is removed", removedPlan)
  , ("a plan across a closed month", planAcrossAClosedMonth)
  , ("a repeated anticipation moves one installment", repeatedAnticipation)
  , ("recurring entries are recorded once", appliedOnce)
  , ("the same fee repeats in two accounts", feeOfTwoAccounts)
  , ("an entry repeats from its month on", repeatsFromItsMonth)
  , ("history does not repeat", historyDoesNotRepeat)
  , ("entries that only look alike", lookAlikes)
  , ("a recurring entry is changed and removed", changedRecurring)
  , ("a recurring entry does not become equal to another", equalRecurring)
  , ("the summary is only of one person", summaryOfOne)
  ]

plans :: Person -> IO Value
plans person = jsonOf (get person "/installment-plans")

firstPlan :: Person -> IO Text
firstPlan person = do
  known <- plans person
  case known ./ "plans.0.id" of
    String identifier -> pure ("/installment-plans/" <> identifier)
    other -> fail (show (encode other))

lifeOfAPlan :: Scenario
lifeOfAPlan person = do
  createPlan person 10_000 3 "2026-04-10"
  before <- plans person
  before ./ "committed_cents" @?= Number 6_667
  june <- month person "2026-06"
  june ./ "transactions.0.amount_cents" @?= Number 3_334
  june ./ "transactions.0.installment.number" @?= Number 3
  path <- firstPlan person
  another person >>= \stranger -> expect 404 (post stranger (path <> "/settle") Null)
  expect 204 (post person (path <> "/anticipate") Null)
  after <- plans person
  after ./ "plans.0.remaining_count" @?= Number 1
  countOf person "2026-04" >>= (@?= Number 2)
  expect 204 (post person (path <> "/settle") Null)
  settled <- plans person
  settled ./ "plans" @?= Array mempty
  april <- month person "2026-04"
  (april ./ "count", april ./ "summary.balance_cents") @?= (Number 2, Number (-10_000))
  countOf person "2026-06" >>= (@?= Number 0)
  expect 409 (post person (path <> "/settle") Null)

removedPlan :: Scenario
removedPlan person = do
  createPlan person 10_000 2 "2026-04-10"
  path <- firstPlan person
  another person >>= \stranger -> expect 404 (delete stranger path)
  expect 204 (delete person path)
  expect 404 (delete person path)
  countOf person "2026-04" >>= (@?= Number 0)
  expect 422 (post person "/installment-plans" (toMonths 121 (entry "x" "outro" "saida" 100 today)))

planAcrossAClosedMonth :: Scenario
planAcrossAClosedMonth person = do
  createPlan person 30_000 3 "2026-03-10"
  path <- firstPlan person
  expect 204 (close person "2026-04")
  open <- plans person
  open ./ "plans.0.paid_count" @?= Number 2
  expect 409 (post person (path <> "/settle") Null)
  expect 409 (post person (path <> "/anticipate") Null)
  expect 204 (delete person path)
  countOf person "2026-04" >>= (@?= Number 1)
  countOf person "2026-05" >>= (@?= Number 0)

repeatedAnticipation :: Scenario
repeatedAnticipation person = do
  key <- newKey
  expect
    201
    (once person "/installment-plans" key (toMonths 3 (entry "Notebook" "outro" "saida" 30_000 today)))
  let anticipate query = post person ("/installment-plans/" <> key <> "/anticipate" <> query) Null
  expect 204 (anticipate "?remaining=2")
  codeOf (anticipate "?remaining=2") >>= (@?= (409, Just "plan_changed"))
  countOf person "2026-04" >>= (@?= Number 2)
  expect 400 (anticipate "?remaining=x")
  expect 204 (anticipate "")
  countOf person "2026-04" >>= (@?= Number 3)

appliedOnce :: Scenario
appliedOnce person = do
  rent <- create person "/recurring" (recurringEntry "Aluguel" 150_000 31)
  expect 409 (post person "/recurring" (recurringEntry "Aluguel" 150_000 31))
  expect 201 (post person "/recurring" (recurringEntry "Internet" 10_000 10))
  record person (entry "Internet" "moradia" "saida" 10_000 "2026-04-10")
  apply person ("/recurring/" <> rent) "2026-04" >>= (@?= Number 1)
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
  april <- month person "2026-04"
  each "transactions" "date" april @?= ["2026-04-10", "2026-04-30"]
  apply person "/recurring" "2026-05" >>= (@?= Number 2)
  another person >>= \stranger -> apply stranger "/recurring" "2026-04" >>= (@?= Number 0)
  known <- jsonOf (get person "/recurring")
  known ./ "1.last_month" @?= "2026-05"

feeOfTwoAccounts :: Scenario
feeOfTwoAccounts person = do
  bank <- createAccount person "Banco" 0
  expect 201 (post person "/recurring" (feeOf bank))
  expect 409 (post person "/recurring" (feeOf bank))
  expect 409 (post person "/recurring" fee)
  other <- createAccount person "Outro banco" 0
  expect 201 (post person "/recurring" (feeOf other))
  apply person "/recurring" "2026-04" >>= (@?= Number 2)
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
  balances person
    >>= (@?= Map.fromList [("Banco", Number (-1_000)), ("Outro banco", Number (-1_000))])
 where
  fee = recurringEntry "Tarifa" 1_000 5
  feeOf account = fee `with` ["account" .= account]

repeatsFromItsMonth :: Scenario
repeatsFromItsMonth person = do
  source <- create person "/transactions" (entry "Luz" "moradia" "saida" 12_345 "2026-04-10")
  let repeated amount = recurringEntry "Luz" amount 12 `with` ["source" .= source]
  another person >>= \stranger -> expect 404 (post stranger "/recurring" (repeated 12_000))
  created <- create person "/recurring" (repeated 12_000)
  known <- jsonOf (get person "/recurring")
  known ./ "0.last_month" @?= "2026-04"
  -- The month already has it, with another amount.
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
  -- It had not started.
  apply person "/recurring" "2026-03" >>= (@?= Number 0)
  apply person "/recurring" "2026-05" >>= (@?= Number 1)
  expect 409 (post person "/recurring" (repeated 1))
  expect 204 (delete person ("/recurring/" <> created))
  expect 201 (post person "/recurring" (repeated 1))
  after <- jsonOf (get person "/recurring")
  length (list after) @?= 1

historyDoesNotRepeat :: Scenario
historyDoesNotRepeat person = do
  expect 204 (archive person [("antigo.csv", csv "Data;Descrição;Valor\n10/04/2026;Luz;-10,00\n")])
  archived <- jsonOf (get person "/archives/transactions")
  let light = recurringEntry "Luz" 1_000 10
  expect 409 (post person "/recurring" (light `with` ["source" .= (archived ./ "0.id")]))
  expect 201 (post person "/recurring" light)
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  countOf person "2026-04" >>= (@?= Number 1)

lookAlikes :: Scenario
lookAlikes person = do
  for_
    [ moved
    , moved `with` ["direction" .= text "entrada"]
    , recurringEntry "Aluguel" 150_000 5
    ]
    (expect 201 . post person "/recurring")
  -- The month has the same rent only in an imported file, which is history.
  record person (entry "Aluguel" "moradia" "saida" 150_000 "2026-04-05")
  file <- bodyOf (get person "/months/2026-04/export")
  expect 204 (delete person "/transactions")
  expect 204 (archive person [("antigo.xlsx", file)])
  apply person "/recurring" "2026-04" >>= (@?= Number 3)
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
  countOf person "2026-04" >>= (@?= Number 3)
 where
  moved = recurringEntry "Transferência" 10_000 10

changedRecurring :: Scenario
changedRecurring person = do
  path <- ("/recurring/" <>) <$> create person "/recurring" (recurringEntry "Aluguel" 150_000 5)
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  expect 204 (put person path (recurringEntry "Aluguel" 160_000 5))
  expect 422 (put person path (recurringEntry "Aluguel" 160_000 0))
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
  april <- month person "2026-04"
  april ./ "transactions.0.amount_cents" @?= Number 150_000
  another person >>= \stranger -> expect 404 (delete stranger path)
  expect 204 (delete person path)
  expect 404 (post person (path <> "/apply?month=2026-04") Null)
  countOf person "2026-04" >>= (@?= Number 1)

equalRecurring :: Scenario
equalRecurring person = do
  expect 201 (post person "/recurring" (rentOn 5))
  path <- ("/recurring/" <>) <$> create person "/recurring" (rentOn 6)
  expect 409 (put person path (rentOn 5))
  expect 204 (put person path (rentOn 6))
  another person >>= \stranger -> expect 404 (put stranger path (rentOn 6))
 where
  rentOn = recurringEntry "Aluguel" 150_000

summaryOfOne :: Scenario
summaryOfOne person = do
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 1_500 10))
  mine <- jsonOf (get person "/recurring/summary")
  mine ./ "expense_cents" @?= Number 1_500
  stranger <- another person
  theirs <- jsonOf (get stranger "/recurring/summary")
  theirs ./ "expense_cents" @?= Number 0
