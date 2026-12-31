module FinTrack.Ledger.Service.EntriesTest (scenarios) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.ByteString.Lazy.Char8 qualified as LazyBytes
import Data.Foldable (for_)
import Data.Text (Text)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit (Assertion, (@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("an entry is recorded, changed and removed", lifeOfAnEntry)
  , ("nobody sees what is not theirs", strangers)
  , ("the months always have the current and the next one", knownMonths)
  , ("what is not valid is refused", invalidRequests)
  , ("a character that the database refuses is an invalid value", refusedCharacter)
  , ("a repeated request creates once", repeatedRequest)
  , ("a repeated request is answered after the month is closed", repeatedAfterClosing)
  , ("several entries are recorded once", batchOnce)
  , ("several entries are recorded together or not at all", batchTogether)
  , ("a removed entry comes back", removedComesBack)
  , ("a removed entry does not come back to what changed", removedStaysOut)
  , ("several entries change at once", selection)
  , ("several entries change together or not at all", selectionTogether)
  , ("a search looks in every month", search)
  , ("the changes since the month before", changes)
  , ("a closed month never changes", closedMonth)
  ]

lifeOfAnEntry :: Scenario
lifeOfAnEntry person = do
  record person (entry "Salário" "outro" "entrada" 500_000 "2026-04-01")
  record person (entry " Mercado " "alimentacao" "saida" 30_000 "2026-04-30")
  record person (entry "Maio" "outro" "saida" 1 "2026-05-01")
  april <- month person "2026-04"
  (april ./ "count", april ./ "summary.balance_cents") @?= (Number 2, Number 470_000)
  april ./ "transactions.1.description" @?= "Mercado"
  market <- ("/transactions/" <>) . mconcat . drop 1 <$> idsOf person "2026-04"
  expect 204 (put person market (entry "Feira" "alimentacao" "saida" 20_000 "2026-04-29"))
  filtered <- month person "2026-04&search=FEI&direction=saida"
  (entryNames filtered, filtered ./ "summary.balance_cents") @?= (["Feira"], Number 480_000)
  expect 204 (delete person market)
  expect 404 (delete person market)
  countOf person "2026-04" >>= (@?= Number 1)
  expect 204 (delete person "/transactions")
  countOf person "2026-04" >>= (@?= Number 0)

strangers :: Scenario
strangers person = do
  stranger <- another person
  path <-
    ("/transactions/" <>) <$> create person "/transactions" (entry "Salário" "outro" "entrada" 1 today)
  countOf stranger "2026-04" >>= (@?= Number 0)
  expect 404 (put stranger path (entry "x" "outro" "saida" 1 today))
  expect 404 (delete stranger path)
  expect 204 (delete stranger "/transactions")
  countOf person "2026-04" >>= (@?= Number 1)

knownMonths :: Scenario
knownMonths person = do
  monthsAre ["2026-05", "2026-04"]
  record person (entry "x" "outro" "saida" 1 "2026-06-01")
  record person (entry "x" "outro" "saida" 1 "2025-12-01")
  monthsAre ["2026-06", "2026-05", "2026-04", "2025-12"]
 where
  monthsAre :: [Text] -> Assertion
  monthsAre wanted =
    jsonOf (get person "/months") >>= (@?= object ["current" .= text "2026-04", "months" .= wanted])

invalidRequests :: Scenario
invalidRequests person = do
  expect 400 (get person "/transactions")
  expect 400 (get person "/transactions?month=2026-04&direction=x")
  expect 400 (post person "/transactions" (object ["unknown" .= number 1]))
  expect 400 (post person "/transactions" (entry "x" "nope" "saida" 1 today))
  expect 413 (sendFile person "POST" "/transactions" (LazyBytes.replicate (2 * 1024 * 1024) 'x'))
  expect 404 (delete person "/transactions/nope")
  fieldsOf (post person "/transactions" (entry " " "outro" "saida" 0 today))
    >>= (@?= (422, ["description", "amount_cents"]))

refusedCharacter :: Scenario
refusedCharacter person = do
  onlyDescription "/transactions" (entry "a\0b" "outro" "saida" 1 today)
  onlyDescription "/recurring" (recurringEntry "a\0b" 1 1)
  expect
    422
    (post person "/transactions" (entry "x" "outro" "saida" 1 today `with` ["note" .= text "a\0b"]))
  expect 422 (post person "/categories" (object ["label" .= text "a\0b"]))
  expect 422 (post person "/categories" (object ["label" .= text "a", "icon" .= text "\0"]))
 where
  onlyDescription path value = fieldsOf (post person path value) >>= (@?= (422, ["description"]))

repeatedRequest :: Scenario
repeatedRequest anybody =
  for_ [("/transactions", market), ("/installment-plans", toMonths 3 market)] $ \(path, content) -> do
    person <- another anybody
    key <- newKey
    first <- once person path key content
    again <- once person path key content
    (first.status, again.status, again.body) @?= (201, 201, first.body)
    countOf person "2026-04" >>= (@?= Number 1)
    let changed = content `with` ["description" .= text "Outra coisa"]
    codeOf (once person path key changed) >>= (@?= (409, Just "already_sent"))
    other <- newKey
    expect 201 (once person path other changed)
    stranger <- another person
    expect 201 (once stranger path key changed)
    expect 400 (once person path "x" changed)
    countOf person "2026-04" >>= (@?= Number 2)
 where
  market = entry "Mercado" "outro" "saida" 10_000 today

repeatedAfterClosing :: Scenario
repeatedAfterClosing person = do
  key <- newKey
  let content = entry "Mercado" "outro" "saida" 10_000 today
  expect 201 (once person "/transactions" key content)
  expect 204 (close person "2026-04")
  expect 201 (once person "/transactions" key content)
  countOf person "2026-04" >>= (@?= Number 1)

batchOnce :: Scenario
batchOnce person = do
  key <- newKey
  expect 204 (once person path key batch)
  expect 204 (once person path key batch)
  countOf person "2026-04" >>= (@?= Number 2)
  countOf person "2026-05" >>= (@?= Number 1)
  expect 409 (once person path key (object ["entries" .= [coffee]]))
  stranger <- another person
  expect 204 (once stranger path key batch)
  expect 204 (post person path batch)
  countOf person "2026-04" >>= (@?= Number 4)
 where
  path = "/transactions/batch"
  coffee = entry "Café" "alimentacao" "saida" 500 today
  batch = object ["entries" .= [coffee, coffee, entry "Maio" "outro" "saida" 1 "2026-05-01"]]

batchTogether :: Scenario
batchTogether person = do
  record person (entry "x" "outro" "saida" 1 "2026-03-01")
  expect 204 (close person "2026-03")
  for_ refused $ \(entries, wanted) -> do
    expect wanted (post person path (object ["entries" .= entries]))
    countOf person "2026-04" >>= (@?= Number 0)
  expect 400 (once person path "x" (object ["entries" .= [good]]))
  expect 400 (post person path (object ["nope" .= number 1]))
 where
  path = "/transactions/batch"
  good = entry "Café" "outro" "saida" 500 today
  refused =
    [ ([], 422)
    , ([good, entry "" "outro" "saida" 1 today], 422)
    , ([good, entry "x" "outro" "saida" 1 "2026-03-31"], 409)
    , ([good, entry "x" ("custom-" <> unknownKey) "saida" 1 today], 422)
    ]

removedComesBack :: Scenario
removedComesBack person = do
  createPlan person 30_000 3 today
  before <- month person "2026-04"
  path <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-04"
  let restore somebody = post somebody (path <> "/restore") Null
  expect 404 (restore person)
  expect 204 (delete person path)
  countOf person "2026-04" >>= (@?= Number 0)
  another person >>= expect 404 . restore
  expect 204 (restore person)
  -- It has its place in the plan again.
  month person "2026-04" >>= (@?= before)
  expect 404 (restore person)

removedStaysOut :: Scenario
removedStaysOut anybody =
  for_ happenings $ \(happen, wanted) -> do
    person <- another anybody
    expect 201 (post person "/recurring" (recurringEntry "Internet" 100 5))
    apply person "/recurring" "2026-04" >>= (@?= Number 1)
    path <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-04"
    record person (entry "x" "outro" "saida" 1 today)
    expect 204 (delete person path)
    happen person
    expect wanted (post person (path <> "/restore") Null)
 where
  happenings =
    [ (\person -> expect 204 (close person "2026-04"), 409)
    , (\person -> apply person "/recurring" "2026-04" >>= (@?= Number 1), 409)
    , (\person -> expect 204 (delete person "/transactions"), 404)
    ]

selection :: Scenario
selection person = do
  for_ ["a", "b", "c"] $ \name -> record person (entry name "outro" "saida" 100 today)
  before <- month person "2026-04"
  every <- idsOf person "2026-04"
  let chosen = take 2 every <> take 1 every
  expect
    204
    (post person "/transactions/category" (object ["ids" .= chosen, "category" .= text "lazer"]))
  changed <- month person "2026-04&category=lazer"
  length (entryNames changed) @?= 2
  expect
    204
    (post person "/transactions/category" (object ["ids" .= every, "category" .= text "outro"]))
  expect 204 (post person "/transactions/delete" (object ["ids" .= chosen]))
  idsOf person "2026-04" >>= (@?= drop 2 every)
  expect 204 (post person "/transactions/restore" (object ["ids" .= chosen]))
  month person "2026-04" >>= (@?= before)

selectionTogether :: Scenario
selectionTogether person = do
  record person (entry "a" "outro" "saida" 100 today)
  mine <- idsOf person "2026-04"
  before <- month person "2026-04"
  stranger <- another person
  for_ ["category", "delete", "restore"] $ \action -> do
    let path = "/transactions/" <> action
        body ids = object (["ids" .= ids] <> ["category" .= text "lazer" | action == "category"])
    expect 404 (post person path (body (unknownKey : mine)))
    expect 422 (post person path (body []))
    expect 404 (post stranger path (body mine))
  expect 422 (post person "/transactions/category" (object ["ids" .= mine]))
  month person "2026-04" >>= (@?= before)
  expect 204 (close person "2026-04")
  expect 409 (post person "/transactions/delete" (object ["ids" .= mine]))
  expect
    409
    (post person "/transactions/category" (object ["ids" .= mine, "category" .= text "lazer"]))

search :: Scenario
search person = do
  for_ ["2025-01-10", "2026-03-10", "2026-04-10"] $ \day -> do
    record person (entry "Farmácia" "saude" "saida" 1_000 day)
    record person (entry "Mercado" "mercado" "saida" 5_000 day)
  expect 204 (close person "2025-01")
  expect
    204
    (archive person [("antigo.csv", csv "Data;Descrição;Valor\n10/04/2024;Farmácia;-1,00\n")])
  found <- searching "search=farmacia"
  -- An imported file is in no month.
  (found ./ "count", found ./ "summary.balance_cents") @?= (Number 3, Number (-3_000))
  each "transactions" "date" found @?= ["2026-04-10", "2026-03-10", "2025-01-10"]
  groceries <- searching "category=mercado&from=2026-01-01"
  groceries ./ "count" @?= Number 2
  nothing <- searching "search=nada"
  nothing ./ "transactions" @?= Array mempty
  expect 400 (get person "/transactions/search?direction=x")
  stranger <- another person
  other <- jsonOf (get stranger "/transactions/search?search=farmacia") :: IO Value
  other ./ "count" @?= Number 0
 where
  searching query = jsonOf (get person ("/transactions/search?" <> query)) :: IO Value

changes :: Scenario
changes person = do
  for_ [("2026-03-10", 1_000), ("2026-03-20", 7_000), ("2026-04-10", 2_500)] $ \(day, amount) ->
    record person (entry "Feira" "mercado" "saida" amount day)
  found <- jsonOf (get person "/months/2026-04/changes")
  found ./ "previous_month" @?= "2026-03"
  found ./ "until" @?= String today
  found ./ "expense.difference_cents" @?= Number 1_500
  each "categories" "total_cents" found @?= [Number 2_500]
  expect 404 (get person "/months/x/changes")

closedMonth :: Scenario
closedMonth person = do
  expect 409 (close person "2026-04")
  record person (entry "Salário" "outro" "entrada" 5_000 "2026-04-01")
  record person (entry "Maio" "outro" "saida" 1 "2026-05-01")
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 1 5))
  expect 204 (close person "2026-04")
  april <- month person "2026-04"
  (april ./ "closed", april ./ "count") @?= (Bool True, Number 1)
  salary <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-04"
  may <- ("/transactions/" <>) . mconcat <$> idsOf person "2026-05"
  let refused = expect 409
  refused (close person "2026-04")
  refused (post person "/transactions" (entry "x" "outro" "saida" 1 today))
  refused (put person salary (entry "x" "outro" "saida" 1 "2026-05-01"))
  refused (put person may (entry "x" "outro" "saida" 1 today))
  refused (delete person salary)
  refused (post person "/recurring/apply?month=2026-04" Null)
  refused (post person "/installment-plans" (toMonths 3 (entry "x" "outro" "saida" 100 "2026-03-10")))
  history <- jsonOf (get person "/archives") :: IO Value
  for_ (each "archives" "id" history) $ \case
    String identifier -> refused (delete person ("/archives/" <> identifier))
    other -> fail (show (encode other))
  expect 204 (delete person "/transactions")
  countOf person "2026-04" >>= (@?= Number 1)
  countOf person "2026-05" >>= (@?= Number 0)
  expect 204 (reopen person "2026-04")
  expect 404 (reopen person "2026-04")
  opened <- month person "2026-04"
  opened ./ "closed" @?= Bool False
  expect 204 (delete person salary)
