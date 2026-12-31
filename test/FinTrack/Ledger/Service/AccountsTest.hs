module FinTrack.Ledger.Service.AccountsTest (scenarios) where

import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Scientific (Scientific)
import Data.Text (Text)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit (Assertion, (@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("accounts have their own balance", ownBalance)
  , ("accounts have different names", differentNames)
  , ("an account follows its entry", followsTheEntry)
  , ("accounts of somebody else are refused", accountsOfOthers)
  , ("a transfer is sent once and respects a closed month", transferOnce)
  , ("a transfer is corrected", correctedTransfer)
  , ("a card has statements", cardStatements)
  , ("a person pays the statement and not the purchases", paysTheStatement)
  , ("an overdue statement stays until it is paid", overdueStatement)
  , ("a scheduled payment is not asked for again", scheduledPayment)
  , ("what is owed from before the list is still asked for", owedFromBefore)
  , ("a debt from before the card was registered is not overdue", oldDebt)
  ]

balancesAre :: Person -> [(Text, Scientific)] -> Assertion
balancesAre person wanted = balances person >>= (@?= Map.fromList [(name, Number amount) | (name, amount) <- wanted])

transferred :: Person -> Value -> Assertion
transferred person = expect 204 . post person "/transfers"

transfers :: Person -> IO Value
transfers person = jsonOf (get person "/transfers")

-- | The path of a transfer, by its place in the list.
transferAt :: Person -> Text -> IO Text
transferAt person place = do
  known <- transfers person
  case known ./ (place <> ".id") of
    String identifier -> pure ("/transfers/" <> identifier)
    other -> fail (show other)

ownBalance :: Scenario
ownBalance person = do
  bank <- createAccount person " Banco " 100_000
  wallet <- createAccount person "Carteira" (-500)
  record person (entryIn bank "entrada" 5_000 today)
  record person (entryIn bank "saida" 2_000 today)
  record person (entryIn bank "saida" 70_000 tomorrow)
  record person (entry "x" "outro" "saida" 9 today)
  balancesAre person [("Banco", 103_000), ("Carteira", -500)]
  before <- month person "2026-04"
  transferred person (transfer bank wallet 3_000 today)
  transferred person (transfer bank wallet 1 tomorrow)
  balancesAre person [("Banco", 100_000), ("Carteira", 2_500)]
  after <- month person "2026-04"
  after ./ "summary" @?= before ./ "summary"
  month person ("2026-04&account=" <> bank) >>= (@?= 3) . length . entryNames
  month person "2026-04&account=none" >>= (@?= ["x"]) . entryNames
  expect 400 (get person "/transactions?month=2026-04&account=x")
  stranger <- another person
  balancesAre stranger []
  latest <- transfers person
  latest ./ "0.date" @?= String tomorrow
  older <- transferAt person "1"
  expect 404 (delete stranger older)
  expect 204 (delete person older)
  balancesAre person [("Banco", 103_000), ("Carteira", -500)]

differentNames :: Scenario
differentNames person = do
  bank <- createAccount person "Banco" 0
  _ <- createAccount person "Carteira" 0
  let path = "/accounts/" <> bank
  expect 409 (post person "/accounts" (named "BANCO" 0))
  expect 409 (put person path (named "carteira" 0))
  expect 422 (put person path (named "" 0))
  expect 204 (put person path (named "Banco novo" 7))
  another person >>= \stranger -> expect 404 (put stranger path (named "BANCO" 0))
  balancesAre person [("Banco novo", 7), ("Carteira", 0)]
  record person (entryIn bank "entrada" 1 today)
  expect 204 (delete person path)
  expect 404 (delete person path)
  balancesAre person [("Banco novo", 8), ("Carteira", 0)]
  expect 201 (post person "/accounts" (named "Banco novo" 0))
 where
  named :: Text -> Int -> Value
  named name initial = object ["name" .= name, "initial_cents" .= initial]

followsTheEntry :: Scenario
followsTheEntry person = do
  bank <- createAccount person "Banco" 0
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 1_000 1 `with` ["account" .= bank]))
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  expect 201 (post person "/installment-plans" (toMonths 3 (entryIn bank "saida" 300 today)))
  expect
    204
    (post person "/transactions/batch" (object ["entries" .= [entryIn bank "entrada" 50 today]]))
  balancesAre person [("Banco", -1_050)]
  every <- idsOf person "2026-04"
  let choose action fields = expect 204 (post person ("/transactions/" <> action) (object (("ids" .= every) : fields)))
  choose "delete" []
  balancesAre person [("Banco", 0)]
  choose "restore" []
  balancesAre person [("Banco", -1_050)]
  choose "account" []
  balancesAre person [("Banco", 0)]
  choose "account" ["account" .= bank]
  balancesAre person [("Banco", -1_050)]

accountsOfOthers :: Scenario
accountsOfOthers person = do
  mine <- createAccount person "Banco" 0
  theirs <- another person >>= \stranger -> createAccount stranger "Banco" 0
  record person (entry "x" "outro" "saida" 1 today)
  every <- idsOf person "2026-04"
  let refused path = expect 422 . post person path
  refused "/transactions" (entryIn theirs "saida" 1 today)
  refused "/recurring" (recurringEntry "Aluguel" 1 1 `with` ["account" .= theirs])
  refused "/transactions/batch" (object ["entries" .= [entryIn theirs "saida" 1 today]])
  refused "/transactions/account" (object ["ids" .= every, "account" .= theirs])
  refused "/transfers" (transfer mine theirs 1 today)
  refused "/transfers" (transfer mine mine 1 today)
  countOf person "2026-04" >>= (@?= Number 1)
  transfers person >>= (@?= Array mempty)

transferOnce :: Scenario
transferOnce person = do
  bank <- createAccount person "Banco" 0
  wallet <- createAccount person "Carteira" 0
  key <- newKey
  let sending amount = once person "/transfers" key (transfer bank wallet amount today)
  expect 204 (sending 5)
  expect 409 (sending 6)
  record person (entry "x" "outro" "saida" 1 today)
  expect 204 (close person "2026-04")
  expect 204 (sending 5)
  expect 409 (post person "/transfers" (transfer bank wallet 5 today))
  path <- transferAt person "0"
  expect 409 (delete person path)
  balancesAre person [("Banco", -5), ("Carteira", 5)]

correctedTransfer :: Scenario
correctedTransfer person = do
  bank <- createAccount person "Banco" 1_000
  wallet <- createAccount person "Carteira" 0
  savings <- createAccount person "Poupança" 0
  transferred person (transfer bank wallet 300 today)
  path <- transferAt person "0"
  expect 204 (put person path (transfer bank savings 200 today))
  balancesAre person [("Banco", 800), ("Carteira", 0), ("Poupança", 200)]
  expect 422 (put person path (transfer bank bank 200 today))
  expect 422 (put person path (transfer bank unknownKey 200 today))
  expect 404 (put person ("/transfers/" <> unknownKey) (transfer bank savings 1 today))
  another person >>= \stranger -> expect 404 (put stranger path (transfer bank savings 1 today))
  record person (entry "x" "outro" "saida" 1 "2026-03-10")
  expect 204 (close person "2026-03")
  expect 409 (put person path (transfer bank savings 200 "2026-03-10"))
  record person (entry "x" "outro" "saida" 1 today)
  expect 204 (close person "2026-04")
  expect 409 (put person path (transfer bank savings 200 "2026-05-10"))
  balancesAre person [("Banco", 800), ("Carteira", 0), ("Poupança", 200)]

statementsOf :: Person -> Text -> IO Value
statementsOf person account = jsonOf (get person ("/accounts/" <> account <> "/statements"))

cardStatements :: Scenario
cardStatements person = do
  card <- createCard person "Cartão" 10 17
  bank <- createAccount person "Banco" 0
  expect 201 (post person "/installment-plans" (toMonths 3 (entryIn card "saida" 900 "2026-04-09")))
  record person (entryIn card "saida" 50 "2026-04-10")
  record person (entryIn bank "saida" 7 today)
  plans <- jsonOf (get person "/installment-plans") :: IO Value
  plans ./ "plans.0.account" @?= String card
  statements <- statementsOf person card
  map (./ "amount_cents") (list statements) @?= map Number [0, 300, 350, 300, 0, 0]
  statements ./ "1.closed" @?= Bool True
  (statements ./ "2.closes_on", statements ./ "2.due_on") @?= ("2026-05-10", "2026-05-17")
  let path = "/accounts/" <> card <> "/statements"
  inside <- jsonOf (get person (path <> "/2026-05-10"))
  (inside ./ "count", inside ./ "summary.balance_cents") @?= (Number 2, Number (-350))
  stranger <- another person
  expect 404 (get person (path <> "/2026-05-11"))
  expect 404 (get person (path <> "/x"))
  expect 404 (get person ("/accounts/" <> bank <> "/statements/2026-05-10"))
  expect 404 (get stranger (path <> "/2026-05-10"))
  transferred person (transfer bank card 120 today `without` "note")
  paid <- statementsOf person card
  paid ./ "1.remaining_cents" @?= Number 180
  statementsOf person bank >>= (@?= Array mempty)
  expect 404 (get stranger path)
  expect 422 . post person "/accounts" $
    object
      [ "name" .= text "x"
      , "initial_cents" .= number 0
      , "card" .= object ["closing_day" .= number 32, "due_day" .= number 0]
      ]
  expect
    204
    (put person ("/accounts/" <> card) (object ["name" .= text "Conta", "initial_cents" .= number 0]))
  statementsOf person card >>= (@?= Array mempty)

upcoming :: Person -> IO Value
upcoming person = jsonOf (get person "/transactions/upcoming")

paysTheStatement :: Scenario
paysTheStatement person = do
  card <- createCard person "Cartão" 10 17
  bank <- createAccount person "Banco" 0
  _ <- createCard person "Vence depois" 10 28
  record person (entryIn card "saida" 300 "2026-04-05")
  record person (entryIn card "saida" 50 "2026-04-16")
  record person (entryIn bank "saida" 7 "2026-04-16")
  next <- upcoming person
  -- Only the one of the bank.
  length (list (next ./ "expenses")) @?= 1
  each "statements" "account" next @?= [String card]
  each "statements" "name" next @?= ["Cartão"]
  each "statements" "due_on" next @?= ["2026-04-17"]
  each "statements" "remaining_cents" next @?= [Number 300]
  transferred person (transfer bank card 300 today)
  after <- upcoming person
  after ./ "statements" @?= Array mempty

overdueStatement :: Scenario
overdueStatement person = do
  card <- createCard person "Cartão" 5 12
  bank <- createAccount person "Banco" 0
  record person (entryIn card "saida" 300 "2026-04-01")
  record person (entryIn card "saida" 50 "2026-04-17")
  next <- upcoming person
  each "statements" "due_on" next @?= ["2026-04-12"]
  each "statements" "overdue" next @?= [Bool True]
  next ./ "expenses" @?= Array mempty
  transferred person (transfer bank card 300 today)
  paid <- upcoming person
  paid ./ "statements" @?= Array mempty
  expect 204 (delete person ("/accounts/" <> card))
  -- Nobody pays the statement of a removed card.
  removed <- upcoming person
  length (list (removed ./ "expenses")) @?= 1

scheduledPayment :: Scenario
scheduledPayment person = do
  card <- createCard person "Cartão" 10 17
  bank <- createAccount person "Banco" 1_000
  record person (entryIn card "saida" 300 "2026-04-05")
  transferred person (transfer bank card 200 tomorrow)
  transferred person (transfer card bank 70 tomorrow)
  statements <- statementsOf person card
  (statements ./ "1.remaining_cents", statements ./ "1.scheduled_cents") @?= (Number 100, Number 200)
  -- Nothing has moved yet.
  balancesAre person [("Banco", 1_000), ("Cartão", -300)]
  transferred person (transfer bank card 100 tomorrow)
  next <- upcoming person
  next ./ "statements" @?= Array mempty

owedFromBefore :: Scenario
owedFromBefore person = do
  card <- createCard person "Cartão" 10 17
  bank <- createAccount person "Banco" 1_000
  record person (entryIn card "saida" 70 "2026-01-05")
  record person (entryIn card "saida" 300 "2026-04-05")
  statements <- statementsOf person card
  map (statements ./) ["0.amount_cents", "0.remaining_cents", "0.carried_cents", "0.payable_cents"]
    @?= map Number [0, 0, 70, 70]
  map (statements ./) ["1.amount_cents", "1.remaining_cents", "1.carried_cents", "1.payable_cents"]
    @?= map Number [300, 300, 0, 300]
  next <- upcoming person
  each "statements" "due_on" next @?= ["2026-03-17", "2026-04-17"]
  next ./ "statements.0.remaining_cents" @?= Number 70
  transferred person (transfer bank card 70 today)
  after <- upcoming person
  each "statements" "remaining_cents" after @?= [Number 300]

oldDebt :: Scenario
oldDebt person = do
  card <-
    create person "/accounts" $
      object
        [ "name" .= text "Cartão"
        , "initial_cents" .= number (-500)
        , "card" .= object ["closing_day" .= number 10, "due_day" .= number 17]
        ]
  statements <- statementsOf person card
  -- It is still told.
  (statements ./ "0.remaining_cents", statements ./ "0.carried_cents") @?= (Number 0, Number 500)
  before <- upcoming person
  before ./ "statements" @?= Array mempty
  record person (entryIn card "saida" 300 "2026-04-05")
  -- A purchase has a due day.
  after <- upcoming person
  each "statements" "remaining_cents" after @?= [Number 300]
