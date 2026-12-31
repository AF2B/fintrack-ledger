-- | What the tests of the whole service say again and again.
module FinTrack.Ledger.Service.World
  ( Scenario
  , today
  , tomorrow

    -- * Values to send
  , entry
  , entryIn
  , recurringEntry
  , transfer
  , with
  , without
  , toMonths

    -- * Acting
  , another
  , create
  , record
  , createAccount
  , createCard
  , createCategory
  , purchase
  , createPlan
  , close
  , reopen
  , apply
  , once
  , newKey
  , archive
  , csv

    -- * Looking
  , month
  , entryNames
  , idsOf
  , countOf
  , balances
  , each
  , list
  , text
  , number
  , unknownKey
  )
where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy (LazyByteString)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Lazy qualified as Lazy
import Data.Text.Lazy.Encoding qualified as Lazy
import Data.UUID.Types qualified as Uuid
import FinTrack.Service.Identifier qualified as Identifier
import FinTrack.Service.Testing
import Test.Tasty.HUnit (Assertion)

-- | What happens to somebody who has nothing yet.
type Scenario = Person -> Assertion

-- | The day of every test.
today :: Text
today = "2026-04-15"

tomorrow :: Text
tomorrow = "2026-04-16"

entry
  :: Text
  -- ^ the description
  -> Text
  -- ^ the category
  -> Text
  -- ^ the direction
  -> Int
  -> Text
  -- ^ the day
  -> Value
entry description category direction amount day =
  object
    [ "description" .= description
    , "category" .= category
    , "direction" .= direction
    , "amount_cents" .= amount
    , "date" .= day
    , "note" .= text ""
    ]

-- | An entry of an account.
entryIn :: Text -> Text -> Int -> Text -> Value
entryIn account direction amount day =
  entry "x" "outro" direction amount day `with` ["account" .= account]

recurringEntry :: Text -> Int -> Int -> Value
recurringEntry description amount day =
  object
    [ "description" .= description
    , "category" .= text "moradia"
    , "direction" .= text "saida"
    , "amount_cents" .= amount
    , "day" .= day
    , "note" .= text ""
    ]

transfer
  :: Text
  -- ^ the account that pays
  -> Text
  -- ^ the account that receives
  -> Int
  -> Text
  -> Value
transfer from to amount day =
  object ["from" .= from, "to" .= to, "amount_cents" .= amount, "date" .= day, "note" .= text ""]

-- | The same value with other fields.
with :: Value -> [Pair] -> Value
with value fields = case value of
  Object known -> Object (KeyMap.union (KeyMap.fromList fields) known)
  other -> other

without :: Value -> Key -> Value
without value name = case value of
  Object known -> Object (KeyMap.delete name known)
  other -> other

-- | A purchase in installments.
toMonths :: Int -> Value -> Value
toMonths count value = value `with` ["installments" .= count]

another :: Person -> IO Person
another person = newPerson person.application

-- | Creates something, and tells its identifier.
create :: Person -> Text -> Value -> IO Text
create person path value = do
  created <- jsonOf (post person path value)
  textOf (created ./ "id")

record :: Person -> Value -> Assertion
record person = expect 201 . post person "/transactions"

createAccount :: Person -> Text -> Int -> IO Text
createAccount person name initial =
  create person "/accounts" (object ["name" .= name, "initial_cents" .= initial])

createCard
  :: Person
  -> Text
  -> Int
  -- ^ the closing day
  -> Int
  -- ^ the due day
  -> IO Text
createCard person name closingDay dueDay =
  create person "/accounts" $
    object
      [ "name" .= name
      , "initial_cents" .= number 0
      , "card" .= object ["closing_day" .= closingDay, "due_day" .= dueDay]
      ]

createCategory :: Person -> Text -> IO Text
createCategory person label = create person "/categories" (object ["label" .= label, "icon" .= text ""])

-- | Records an expense of one real today, and tells its identifier.
purchase :: Person -> IO Text
purchase person = create person "/transactions" (entry "Geladeira" "outro" "saida" 100 today)

createPlan :: Person -> Int -> Int -> Text -> Assertion
createPlan person amount count day =
  expect
    201
    (post person "/installment-plans" (toMonths count (entry "Notebook" "outro" "saida" amount day)))

close :: Person -> Text -> IO Reply
close person name = post person ("/months/" <> name <> "/close") Null

reopen :: Person -> Text -> IO Reply
reopen person name = post person ("/months/" <> name <> "/reopen") Null

-- | Records the recurring entries of a month, and tells how many were new.
apply
  :: Person
  -> Text
  -- ^ the path: all of them, or a single one
  -> Text
  -- ^ the month
  -> IO Value
apply person path name = do
  applied <- jsonOf (post person (path <> "/apply?month=" <> name) Null)
  pure (applied ./ "created")

-- | Sends a request that has a name, so that it counts once.
once :: Person -> Text -> Text -> Value -> IO Reply
once person path key = send person "POST" path [("Idempotency-Key", encodeUtf8 key)] . encode

newKey :: IO Text
newKey = Uuid.toText <$> Identifier.new

-- | Imports files as history.
archive :: Person -> [(Text, LazyByteString)] -> IO Reply
archive person = sendFiles person "/archives"

-- | The bytes of a file of text.
csv :: Text -> LazyByteString
csv = Lazy.encodeUtf8 . Lazy.fromStrict

-- | A month, with the filters that come after it.
month :: Person -> Text -> IO Value
month person query = jsonOf (get person ("/transactions?month=" <> query))

entryNames :: Value -> [Value]
entryNames = each "transactions" "description"

-- | The identifiers of the entries of a month.
idsOf :: Person -> Text -> IO [Text]
idsOf person name = month person name >>= mapM textOf . each "transactions" "id"

countOf :: Person -> Text -> IO Value
countOf person name = (./ "count") <$> month person name

balances :: Person -> IO (Map Text Value)
balances person = do
  accounts <- list <$> jsonOf (get person "/accounts")
  Map.fromList <$> mapM (\one -> (,one ./ "balance_cents") <$> textOf (one ./ "name")) accounts

-- | One field of every item of a list.
each
  :: Text
  -- ^ the path to the list
  -> Text
  -- ^ the field
  -> Value
  -> [Value]
each path field value = map (./ field) (list (value ./ path))

list :: Value -> [Value]
list = \case
  Array items -> toList items
  _ -> []

textOf :: Value -> IO Text
textOf = \case
  String content -> pure content
  other -> fail ("expected a text but got " <> show other)

text :: Text -> Text
text = id

number :: Int -> Int
number = id

-- | An identifier that names nothing.
unknownKey :: Text
unknownKey = "00000000-0000-7000-8000-000000000000"
