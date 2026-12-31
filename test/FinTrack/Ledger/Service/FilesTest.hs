module FinTrack.Ledger.Service.FilesTest (scenarios) where

import Data.Aeson (Value (..), object, (.=))
import Data.ByteString.Lazy.Char8 qualified as LazyBytes
import Data.Foldable (for_)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Category (Builtin)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit (assertBool, (@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("an exported month can be imported", exportedMonth)
  , ("imported entries go to the account that the file names", namedAccounts)
  , ("files are imported together or not at all", importTogether)
  , ("closed months are compared", comparedMonths)
  , ("a reviewed file records nothing", reviewRecordsNothing)
  , ("a review refuses what nobody can review", refusedReview)
  , ("a review knows an account that was created again", accountCreatedAgain)
  , ("categories of a person", ownCategories)
  , ("a category is suggested", suggestedCategory)
  , ("a backup brings everything back", wholeBackup)
  , ("a refused backup changes nothing", refusedBackup)
  , ("a backup may be larger than any other file", largeBackup)
  ]

history :: Person -> IO Value
history person = jsonOf (get person "/archives")

exportedMonth :: Scenario
exportedMonth person = do
  violin <- createCategory person "Violão"
  record person (entry "Ração" violin "saida" 12_345 "2026-04-10")
  file <- bodyOf (get person "/months/2026-04/export")
  expect 204 (archive person [("a.xlsx", file), ("b.xlsx", file)])
  expect 204 (archive person [("a.xlsx", file)])
  known <- history person
  each "archives" "origin" known @?= ["importacao", "importacao"]
  known ./ "archives.0.summary.balance_cents" @?= Number (-12_345)
  -- An import is only history.
  countOf person "2026-04" >>= (@?= Number 1)
  for_ (take 1 (each "archives" "id" known)) $ \case
    String identifier -> expect 204 (delete person ("/archives/" <> identifier))
    other -> fail (show other)
  after <- history person
  length (each "archives" "id" after) @?= 1
  whole <- bodyOf (get person "/archives/export")
  assertBool "the history is a file" (not (LazyBytes.null whole))
  archived <- jsonOf (get person "/archives/transactions")
  archived ./ "0.description" @?= "Ração"

namedAccounts :: Scenario
namedAccounts person = do
  bank <- createAccount person "Banco" 10_000
  let wanted = [(String bank, ""), (Null, "Conta no arquivo: Nubank")]
      lineOf one = (one ./ "account", one ./ "note")
  reviewed <- jsonOf (sendFiles person "/transactions/review" file)
  map lineOf (list (reviewed ./ "entries")) @?= wanted
  -- A review records nothing.
  balances person >>= (@?= Map.fromList [("Banco", Number 10_000)])
  each "entries" "unknown_account" reviewed
    @?= [Null, object ["name" .= text "Nubank", "note" .= text ""]]
  stranger <- another person
  theirs <- jsonOf (sendFiles stranger "/transactions/review" file)
  theirs ./ "entries.0.account" @?= Null
  expect 204 (archive person file)
  expect 204 (archive person file)
  -- The second one replaces the first.
  balances person >>= (@?= Map.fromList [("Banco", Number 7_500)])
  archived <- jsonOf (get person "/archives/transactions")
  sort (map (show . lineOf) (list archived)) @?= sort (map show wanted)
 where
  file =
    [
      ( "casa.csv"
      , csv "Data;Descrição;Valor;Conta\n10/04/2026;Mercado;-25,00;banco\n11/04/2026;Feira;-1,00;Nubank\n"
      )
    ]

importTogether :: Scenario
importTogether person = do
  record person (entry "x" "outro" "saida" 1 today)
  file <- bodyOf (get person "/months/2026-04/export")
  refusedFile [("good.xlsx", file), ("bad.xlsx", "x")] >>= (@?= (422, "bad.xlsx"))
  archivesAre 0
  expect 204 (close person "2026-04")
  expect 409 (archive person [("good.xlsx", file), ("2026-04.xlsx", file)])
  archivesAre 1
  expect 422 (archive person [])
  -- One would replace the other.
  refusedFile [("a.xlsx", file), ("other/a.xlsx", file)] >>= (@?= (422, "a.xlsx"))
  archivesAre 1
 where
  archivesAre count = history person >>= (@?= count) . length . each "archives" "id"
  refusedFile files = do
    reply <- archive person files
    body <- jsonOf (pure reply{status = 200})
    pure (reply.status, body ./ "lines.0.file")

comparedMonths :: Scenario
comparedMonths person = do
  record person (entry "a" "outro" "entrada" 5_000 "2026-03-01")
  record person (entry "b" "outro" "saida" 2_000 "2026-04-01")
  expect 204 (close person "2026-03")
  expect 204 (close person "2026-04")
  known <- history person
  map (known ./) ["archives.0.name", "archives.0.origin"] @?= ["2026-03.xlsx", "fechamento"]
  known ./ "archives.0.summary.balance_cents" @?= Number 5_000
  known ./ "months.1.accumulated_cents" @?= Number 3_000
  theirs <- another person >>= history
  theirs ./ "archives" @?= Array mempty
  expect 204 (delete person "/archives")
  cleared <- history person
  cleared ./ "archives" @?= Array mempty
  countOf person "2026-04" >>= (@?= Number 0)

review :: Person -> Text -> IO Value
review person content = jsonOf (sendFiles person "/transactions/review" [("banco.csv", csv content)])

reviewRecordsNothing :: Scenario
reviewRecordsNothing person = do
  record person (entry "Feira" "mercado" "saida" 9_000 "2026-04-11")
  record person (entry "Pix Joana" "lazer" "saida" 1 "2026-04-01")
  record person (entry "x" "outro" "saida" 1 "2026-03-01")
  expect 204 (close person "2026-03")
  reviewed <- review person statement
  map lineOf (list (reviewed ./ "entries"))
    @?= [ ["Aluguel", "moradia", Null, Bool True]
        , ["UBER *TRIP 8842", "transporte", Null, Bool False]
        , ["COMPRA HORTIFRUTI", "mercado", "Feira", Bool False]
        , ["PIX JOANA", "lazer", Null, Bool False]
        ]
  countOf person "2026-04" >>= (@?= Number 2)
  countOf person "2026-03" >>= (@?= Number 1)
  theirs <- another person >>= \stranger -> review stranger statement
  theirs ./ "entries.2.repeats" @?= Null
 where
  lineOf one = map (one ./) ["description", "category", "repeats", "closed"]
  statement =
    "Data;Descrição;Valor\n\
    \10/04/2026;UBER *TRIP 8842;-25,00\n\
    \11/04/2026;COMPRA HORTIFRUTI;-90,00\n\
    \12/04/2026;PIX JOANA;-10,00\n\
    \01/03/2026;Aluguel;-1.500,00\n"

refusedReview :: Scenario
refusedReview person = do
  expect 422 (sendFiles person path [])
  expect 422 (sendFiles person path [("a.csv", "x")])
  reply <-
    sendFiles
      person
      path
      [("longo.csv", csv ("Data;Valor\n" <> Text.replicate 5_001 "10/04/2026;-1,00\n"))]
  reply.status @?= 422
  body <- jsonOf (pure reply{status = 200})
  body ./ "lines.0.file" @?= "longo.csv"
  case body ./ "lines.0.column" of
    String told -> assertBool "it tells the limit" ("5.000" `Text.isInfixOf` told)
    other -> fail (show other)
 where
  path = "/transactions/review"

-- | The file of the month only has the name of the account, which now belongs to another one.
accountCreatedAgain :: Scenario
accountCreatedAgain person = do
  bank <- createAccount person "Banco" 0
  record person (entry "Feira" "mercado" "saida" 9_000 "2026-04-11" `with` ["account" .= bank])
  expect 204 (delete person ("/accounts/" <> bank))
  _ <- createAccount person "banco" 0
  file <- bodyOf (get person "/months/2026-04/export")
  reviewed <- jsonOf (sendFiles person "/transactions/review" [("abril.xlsx", file)])
  reviewed ./ "entries.0.repeats" @?= "Feira"

ownCategories :: Scenario
ownCategories person = do
  categories >>= (@?= length [minBound .. maxBound :: Builtin]) . length
  violin <- createCategory person "Violão"
  let labelled name = object ["label" .= text name]
  expect 409 (post person "/categories" (labelled "violão"))
  expect 409 (post person "/categories" (labelled "Lazer"))
  expect 422 (post person "/categories" (labelled " "))
  record person (entry "Cordas" violin "saida" 1 today)
  another person >>= \stranger -> expect 422 (post stranger "/transactions" (entry "x" violin "saida" 1 today))
  expect 404 (delete person "/categories/moradia")
  expect 204 (delete person ("/categories/" <> violin))
  expect 404 (delete person ("/categories/" <> violin))
  every <- categories
  map (\one -> map (one ./) ["id", "label", "removed"]) (drop (length every - 1) every)
    @?= [[String violin, "Violão", Bool True]]
  countOf person "2026-04" >>= (@?= Number 1)
  again <- createCategory person "Violão"
  assertBool "it is another category" (again /= violin)
 where
  categories = list <$> jsonOf (get person "/categories")

suggestedCategory :: Scenario
suggestedCategory person = do
  suggested person "Uber%20centro" >>= (@?= ("transporte", "saida"))
  suggested person "Sal%C3%A1rio" >>= (@?= ("salario", "entrada"))
  suggested person "Zzz" >>= (@?= (Null, Null))
  suggested person "" >>= (@?= (Null, Null))
  record person (entry "Zzz 12" "lazer" "saida" 1 today)
  suggested person "zzz%2099" >>= (@?= ("lazer", "saida"))
  -- What a person did is only theirs.
  stranger <- another person
  suggested stranger "zzz" >>= (@?= (Null, Null))
 where
  suggested somebody description = do
    found <- jsonOf (get somebody ("/categories/suggestion?description=" <> description))
    pure (found ./ "category", found ./ "direction")

wholeBackup :: Scenario
wholeBackup person = do
  violin <- createCategory person "Violão"
  old <- createCategory person "Velha"
  expect 204 (delete person ("/categories/" <> old))
  record person (entry "Ração" violin "saida" 12_345 "2026-03-10")
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 150_000 5))
  _ <- apply person "/recurring" "2026-03"
  bank <- createAccount person "Banco" 100
  wallet <- createAccount person "Carteira" 0
  _ <- createCard person "Cartão" 25 5
  record person (entryIn bank "saida" 7 "2026-04-02")
  expect 204 (post person "/transfers" (transfer bank wallet 50 today))
  expect 204 (delete person ("/accounts/" <> wallet))
  expect 204 (close person "2026-03")
  createPlan person 30_000 3 "2026-04-10"
  file <- bodyOf (get person "/months/2026-03/export")
  expect 204 (archive person [("a.xlsx", file)])
  backup <- bodyOf (get person "/backup")
  other <- another person
  record other (entry "Some" "outro" "saida" 1 "2026-03-10")
  before <- bodyOf (get other "/backup")
  expect 204 (sendFile other "PUT" "/backup?dry_run=true" backup)
  bodyOf (get other "/backup") >>= (@?= before)
  expect 204 (sendFile other "PUT" "/backup" backup)
  bodyOf (get other "/backup") >>= (@?= backup)
  balances other
    >>= (@?= Map.fromList [("Banco", Number 43), ("Carteira", Number 50), ("Cartão", Number 0)])
  apply other "/recurring" "2026-04" >>= (@?= Number 1)
  mine <- history person
  history other >>= (@?= mine)

refusedBackup :: Scenario
refusedBackup person = do
  record person (entry "x" "outro" "saida" 1 today)
  backup <- jsonOf (get person "/backup")
  let transactions = list (backup ./ "transactions")
  expect 422 (put person "/backup" (backup `with` ["transactions" .= (transactions <> transactions)]))
  expect 400 (put person "/backup" (object ["x" .= number 1]))
  countOf person "2026-04" >>= (@?= Number 1)

-- | The receipts alone may take 27 MB of the file, and the entries come on top of them.
largeBackup :: Scenario
largeBackup person = do
  expect 204 (sendFile person "PUT" "/backup" (spaces (32 * megabyte + 1)))
  expect 413 (sendFile person "PUT" "/backup" (spaces (64 * megabyte + 1)))
 where
  megabyte = 1024 * 1024
  spaces size = "{" <> LazyBytes.replicate (size - 2) ' ' <> "}"
