module FinTrack.Ledger.BackupTest (tests) where

import Data.Aeson (Result (..), Value (..), fromJSON, object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Key, Pair)
import Data.Either (fromLeft)
import Data.Functor.Identity (Identity (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types qualified as Uuid
import FinTrack.Ledger.Backup
import FinTrack.Ledger.Sample
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "backups"
    [ testCase "an empty one is valid" $ placesOf (object []) @?= Right (object [])
    , testCase "one with everything reads back" $ do
        written <- either (fail . show) pure (restored backup)
        restored (toJSON written) @?= Right written
    , testGroup "a broken item is told by its place" (map brokenCase broken)
    ]
 where
  placesOf value = object [] <$ restored value
  brokenCase (name, list, change, place) =
    testCase name $ do
      -- What depends on a broken item is broken too.
      let places = fromLeft [] (restored (changeFirst list change backup))
      assertBool (show places) (place `elem` places)

restored :: Value -> Either [Text] Backup
restored value = case fromJSON value of
  Error problem -> Left [Text.pack problem]
  Success draft -> check (date "2026-04-15") draft

broken :: [(String, Key, [Pair], Text)]
broken =
  [ ("built-in category", "categories", ["id" .= text "outro"], "categories[0]")
  , ("unknown category", "transactions", ["category" .= custom 99], "transactions[0]")
  , ("name that the database refuses", "archives", ["name" .= text "a\0"], "archives[0]")
  , ("closing without a month", "archives", ["month" .= Null], "archives[0]")
  , ("open entry in a closed month", "transactions", ["archive_id" .= Null], "transactions[0]")
  , ("unknown archive", "transactions", ["archive_id" .= key 99], "transactions[0]")
  , ("recurring day", "recurring", ["day" .= number 40], "recurring[0]")
  ,
    ( "installment out of the plan"
    , "transactions"
    , ["installment" .= installment 3 2]
    , "transactions[0]"
    )
  ,
    ( "installments that nobody can count"
    , "transactions"
    , ["installment" .= installment 1 3_000_000_000]
    , "transactions[0]"
    )
  , ("transfer to the same account", "transfers", ["to" .= key 3], "transfers[0]")
  ,
    ( "card without a due day"
    , "accounts"
    , ["card" .= object ["closing_day" .= number 5]]
    , "accounts[0]"
    )
  , ("receipt of nobody", "receipts", ["transaction_id" .= key 99], "receipts[0]")
  ]
 where
  installment place count = object ["plan_id" .= key 9, "number" .= number place, "count" .= number count]

text :: Text -> Text
text = id

number :: Int -> Int
number = id

custom :: Int -> Text
custom identifier = "custom-" <> Uuid.toText (key (fromIntegral identifier))

changeFirst :: Key -> [Pair] -> Value -> Value
changeFirst list changes = \case
  Object whole -> Object (runIdentity (KeyMap.alterF (Identity . fmap inList) list whole))
  other -> other
 where
  inList items = case fromJSON items of
    Success (Object item : others) -> toJSON (Object (KeyMap.union (KeyMap.fromList changes) item) : others)
    _ -> items

backup :: Value
backup =
  object
    [ "categories" .= [object ["id" .= custom 1, "label" .= text "Pets", "icon" .= text "x"]]
    , "recurring"
        .= [ object
               [ "id" .= key 2
               , "description" .= text "Aluguel"
               , "category" .= text "moradia"
               , "direction" .= text "saida"
               , "amount_cents" .= number 150_000
               , "day" .= number 31
               ]
           ]
    , "accounts"
        .= [ object ["id" .= key 3, "name" .= text "Banco", "initial_cents" .= number (-5)]
           , object
               [ "id" .= key 4
               , "name" .= text "Cartão"
               , "initial_cents" .= number 0
               , "card" .= object ["closing_day" .= number 25, "due_day" .= number 5]
               ]
           ]
    , "transfers"
        .= [ object
               [ "id" .= key 5
               , "from" .= key 3
               , "to" .= key 4
               , "amount_cents" .= number 10
               , "date" .= text "2026-04-12"
               ]
           ]
    , "archives"
        .= [ object
               [ "id" .= key 6
               , "name" .= text "2026-04.xlsx"
               , "origin" .= text "fechamento"
               , "month" .= text "2026-04"
               , "registered_on" .= text "2026-05-01"
               ]
           ]
    , "transactions"
        .= [ object
               [ "id" .= key 7
               , "description" .= text "Ração"
               , "category" .= custom 1
               , "direction" .= text "saida"
               , "amount_cents" .= number 100
               , "date" .= text "2026-04-10"
               , "archive_id" .= key 6
               ]
           ]
    , "receipts" .= [object ["transaction_id" .= key 7, "content" .= text "JVBERi0xLjc="]]
    ]
