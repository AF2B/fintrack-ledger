module FinTrack.Ledger.Service.JournalTest (scenarios) where

import Data.Aeson (Value (..), object, (.=))
import Data.Foldable (for_)
import Data.Text qualified as Text
import Data.Time.Calendar (addDays)
import Data.Time.Clock (getCurrentTime, utctDay)
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit ((@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("any action is undone, from the last one", undoneActions)
  , ("an undone action is undone too", redone)
  , ("what a purchase in installments changed comes back", settledPlan)
  , ("a recurring entry is expected again", unapplied)
  , ("nobody undoes what a later action changed, or what is closed", refusedUndo)
  , ("closing and importing change no entry", otherActions)
  , ("a month as it was on another day", anotherDay)
  , ("erasing everything leaves nothing behind", nothingLeft)
  , ("a long journal has pages", pages)
  ]

undoneActions :: Scenario
undoneActions person = do
  identifier <- create person "/transactions" market
  let path = "/transactions/" <> identifier
  expect 204 (put person path (market `with` ["amount_cents" .= number 20_000]))
  expect 204 (put person path (market `with` ["amount_cents" .= number 20_000])) -- nothing changed
  expect 204 (delete person path)
  journal <- journalOf person
  each "actions" "removed" journal @?= [Number 1, Number 0, Number 0]
  each "actions" "changed" journal @?= [Number 0, Number 1, Number 0]
  each "actions" "created" journal @?= [Number 0, Number 0, Number 1]
  each "actions" "can_undo" journal @?= [Bool True, Bool False, Bool False]
  journal ./ "actions.1.entries.0.before.amount_cents" @?= Number 10_000
  journal ./ "actions.1.entries.0.after.amount_cents" @?= Number 20_000
  (journal ./ "actions.0.entries.0.after", journal ./ "actions.2.entries.0.before") @?= (Null, Null)
  expect 204 (undoAt person 0 journal)
  april <- month person "2026-04"
  (each "transactions" "id" april, april ./ "transactions.0.amount_cents")
    @?= ([String identifier], Number 20_000)
  -- What came back is not deleted anymore.
  expect 404 (post person (path <> "/restore") Null)
  codeOf (undoAt person 1 journal) >>= (@?= (409, Just "changed_since"))

redone :: Scenario
redone person = do
  record person market
  first <- journalOf person
  expect 204 (undoAt person 0 first)
  countOf person "2026-04" >>= (@?= Number 0)
  second <- journalOf person
  expect 204 (undoAt person 0 second)
  countOf person "2026-04" >>= (@?= Number 1)
  journalOf person >>= (@?= [Bool True, Bool False, Bool False]) . each "actions" "can_undo"

settledPlan :: Scenario
settledPlan person = do
  createPlan person 90_000 3 today
  before <- month person "2026-04"
  plan <- planOf before
  expect 204 (post person ("/installment-plans/" <> plan <> "/settle") Null)
  countOf person "2026-05" >>= (@?= Number 0)
  journal <- journalOf person
  (journal ./ "actions.0.removed", journal ./ "actions.0.changed") @?= (Number 2, Number 1)
  expect 204 (undoAt person 0 journal)
  month person "2026-04" >>= (@?= before)
  countOf person "2026-05" >>= (@?= Number 1)
 where
  planOf view = case view ./ "transactions.0.installment.plan_id" of
    String plan -> pure plan
    other -> fail (show other)

unapplied :: Scenario
unapplied person = do
  expect 201 (post person "/recurring" (recurringEntry "Aluguel" 150_000 5))
  apply person "/recurring" "2026-04" >>= (@?= Number 1)
  journalOf person >>= expect 204 . undoAt person 0
  monthsOfFirst >>= (@?= [])
  journalOf person >>= expect 204 . undoAt person 0
  monthsOfFirst >>= (@?= [String "2026-04"])
  apply person "/recurring" "2026-04" >>= (@?= Number 0)
 where
  monthsOfFirst = do
    known <- jsonOf (get person "/recurring")
    pure (concatMap (list . (./ "applied_months")) (take 1 (list known)))

refusedUndo :: Scenario
refusedUndo person = do
  record person market
  journal <- journalOf person
  stranger <- another person
  expect 404 (undoAt stranger 0 journal)
  journalOf stranger >>= (@?= []) . each "actions" "id"
  expect 404 (post person ("/transactions/journal/" <> unknownKey <> "/undo") Null)
  expect 204 (close person "2026-04")
  codeOf (undoAt person 0 journal) >>= (@?= (409, Just "month_closed"))
  expect 204 (reopen person "2026-04")
  expect 204 (undoAt person 0 journal)

otherActions :: Scenario
otherActions person = do
  record person market
  expect 204 (close person "2026-04")
  expect 204 (reopen person "2026-04")
  imported <- archive person [("2025.csv", csv "Data;Descrição;Valor\n10/01/2025;Mercado;-10,00\n")]
  (imported.status < 300) @?= True
  journalOf person >>= (@?= 1) . length . each "actions" "id"

anotherDay :: Scenario
anotherDay person = do
  record person market
  now <- utctDay <$> getCurrentTime
  let day ahead = Text.pack (show (addDays ahead now))
      compared query = jsonOf (get person ("/transactions/journal/month?month=2026-04&on=" <> query))
  yesterday <- compared (day (-1))
  (yesterday ./ "before.count", yesterday ./ "after.expense_cents") @?= (Number 0, Number 10_000)
  each "differences" "before" yesterday @?= [Null]
  map (./ "description") (each "differences" "after" yesterday) @?= ["Mercado"]
  same <- compared (day (-2) <> "&until=" <> day (-1))
  (same ./ "after.expense_cents", same ./ "differences") @?= (Number 0, Array mempty)
  tomorrow' <- compared (day 1)
  (tomorrow' ./ "before.count", tomorrow' ./ "differences") @?= (Number 1, Array mempty)
  for_ [(day (-400), "on"), (day 0 <> "&until=" <> day (-1), "until")] $ \(query, field) ->
    fieldsOf (get person ("/transactions/journal/month?month=2026-04&on=" <> query))
      >>= (@?= (422, [field]))

nothingLeft :: Scenario
nothingLeft person = do
  record person market
  expect 204 (delete person "/transactions")
  journalOf person >>= (@?= []) . each "actions" "id"
  record person market
  backup <- bodyOf (get person "/backup")
  expect 204 (sendFile person "PUT" "/backup" backup)
  journalOf person >>= (@?= []) . each "actions" "id"
  -- The next action is known again.
  record person market
  journalOf person >>= (@?= 1) . length . each "actions" "id"

pages :: Scenario
pages person = do
  for_ [1 .. pageSize + 1] $ \amount -> record person (market `with` ["amount_cents" .= number amount])
  newest <- journalOf person
  length (each "actions" "id" newest) @?= pageSize
  case newest ./ "next" of
    Number place -> do
      oldest <-
        jsonOf (get person ("/transactions/journal?before=" <> Text.pack (show (truncate place :: Int))))
      map (./ "0.after.amount_cents") (each "actions" "entries" oldest) @?= [Number 1]
      oldest ./ "next" @?= Null
    other -> fail (show other)
 where
  pageSize = 30

market :: Value
market = entry "Mercado" "alimentacao" "saida" 10_000 today

journalOf :: Person -> IO Value
journalOf person = jsonOf (get person "/transactions/journal")

-- | Undoes one of the actions of a journal, by its place there.
undoAt :: Person -> Int -> Value -> IO Reply
undoAt person place journal = case journal ./ ("actions." <> Text.show place <> ".id") of
  String action -> post person ("/transactions/journal/" <> action <> "/undo") (object [])
  other -> fail ("no action there: " <> show other)
