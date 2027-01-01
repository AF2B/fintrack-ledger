module FinTrack.Ledger.Service.AttachmentsTest (scenarios) where

import Control.Monad (replicateM_)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteString.Lazy (LazyByteString)
import Data.ByteString.Lazy.Char8 qualified as LazyBytes
import Data.Foldable (for_)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Service.World
import FinTrack.Service.Testing
import Test.Tasty.HUnit (Assertion, assertBool, (@?=))

scenarios :: [(String, Scenario)]
scenarios =
  [ ("a receipt follows its entry", receiptFollows)
  , ("receipts that are refused", refusedReceipts)
  , ("a backup leaves out the receipt of a removed entry", backupOfRemoved)
  , ("a backup refuses loose receipts", looseReceipts)
  , ("a coupon follows its entry", couponFollows)
  , ("coupons that are refused", refusedCoupons)
  , ("a coupon finds its entry", couponFinds)
  , ("prices, and the backup of the coupons", prices)
  ]

picture :: LazyByteString
picture = "\x89PNG\r\n\x1a\n synthetic"

receiptOf :: Text -> Text
receiptOf identifier = "/transactions/" <> identifier <> "/receipt"

attach :: Person -> Text -> LazyByteString -> IO Reply
attach person identifier = sendFile person "PUT" (receiptOf identifier)

-- | Checks which entries of this month have a receipt.
provedAre :: Person -> [Bool] -> Assertion
provedAre person wanted = do
  april <- month person "2026-04"
  map (== Bool True) (each "transactions" "has_receipt" april) @?= wanted

receiptFollows :: Scenario
receiptFollows person = do
  identifier <- purchase person
  let receipt = receiptOf identifier
      path = "/transactions/" <> identifier
  expect 404 (get person receipt)
  provedAre person [False]
  expect 204 (attach person identifier "%PDF-1.7")
  expect 204 (attach person identifier picture)
  bodyOf (get person receipt) >>= (@?= picture)
  provedAre person [True]
  stranger <- another person
  expect 404 (get stranger receipt)
  expect 404 (attach stranger identifier picture)
  expect 204 (delete person path)
  expect 204 (post person (path <> "/restore") Null)
  -- It comes back with its receipt.
  provedAre person [True]
  expect 204 (close person "2026-04")
  expect 409 (attach person identifier picture)
  expect 409 (delete person receipt)
  expect 200 (get person receipt)
  expect 204 (reopen person "2026-04")
  expect 204 (delete person receipt)
  expect 204 (delete person receipt)
  expect 404 (get person receipt)
  expect 204 (attach person identifier picture)
  expect 204 (delete person "/transactions")
  expect 404 (get person receipt)

refusedReceipts :: Scenario
refusedReceipts person = do
  identifier <- purchase person
  expect 422 (attach person identifier "<html>")
  expect 422 (attach person identifier "")
  expect 413 (attach person identifier (largest <> "\0"))
  replicateM_ (receiptsLimit - 1) (purchase person >>= \one -> expect 204 (attach person one largest))
  final <- purchase person
  expect 204 (attach person final largest)
  -- It takes the place of the same file.
  expect 204 (attach person final largest)
  extra <- purchase person
  expect 409 (attach person extra picture)
  -- Somebody who has no more room still has a backup that works.
  backup <- bodyOf (get person "/backup")
  other <- another person
  expect 204 (sendFile other "PUT" "/backup" backup)
  after <- bodyOf (get other "/backup")
  assertBool "the backup is the same" (after == backup)
 where
  receiptsLimit = 10 -- of the largest ones
  largest = picture <> LazyBytes.replicate (2 * 1024 * 1024 - LazyBytes.length picture) '\0'

backupOfRemoved :: Scenario
backupOfRemoved person = do
  identifier <- purchase person
  expect 204 (attach person identifier picture)
  expect 204 (delete person ("/transactions/" <> identifier))
  backup <- bodyOf (get person "/backup")
  other <- another person
  expect 204 (sendFile other "PUT" "/backup" backup)

looseReceipts :: Scenario
looseReceipts person = do
  identifier <- purchase person
  expect 204 (attach person identifier picture)
  backup <- jsonOf (get person "/backup")
  let receipt = backup ./ "receipts.0"
      loose =
        [ [receipt, receipt]
        , [receipt `with` ["transaction_id" .= unknownKey]]
        , [receipt `with` ["content" .= text "AAAA"]]
        ]
  for_ loose $ \receipts -> do
    (status, fields) <- fieldsOf (put person "/backup" (backup `with` ["receipts" .= receipts]))
    status @?= 422
    assertBool "it tells the receipt" (any tellsReceipt fields)
  provedAre person [True]
 where
  tellsReceipt = \case
    String field -> "receipts[" `Text.isPrefixOf` field
    _ -> False

couponOf :: Text -> Text
couponOf identifier = "/transactions/" <> identifier <> "/coupon"

-- | A coupon with a single item, of the amount of a 'purchase'.
coffee
  :: Text
  -- ^ the digit that its key repeats
  -> Text
  -- ^ the day
  -> Int
  -- ^ the price of the coffee
  -> Value
coffee digit day price =
  object
    [ "access_key" .= Text.replicate 44 digit
    , "store" .= text "Mercado Azul"
    , "date" .= day
    , "total_cents" .= number 100
    , "items"
        .= [ object
               [ "description" .= text "Café 500g"
               , "code" .= text "1"
               , "quantity_e4" .= number 10_000
               , "unit" .= text "UN"
               , "unit_price_cents" .= price
               , "total_cents" .= price
               ]
           ]
    ]

couponFollows :: Scenario
couponFollows person = do
  identifier <- purchase person
  let coupon = couponOf identifier
      path = "/transactions/" <> identifier
      content = coffee "1" today 100
  expect 404 (get person coupon)
  expect 204 (put person coupon content)
  expect 204 (put person coupon content)
  jsonOf (get person coupon) >>= (@?= content)
  stranger <- another person
  expect 404 (get stranger coupon)
  expect 404 (put stranger coupon content)
  other <- couponOf <$> purchase person
  expect 409 (put person other content)
  expect 204 (delete person path)
  expect 404 (get person coupon)
  expect 204 (post person (path <> "/restore") Null)
  expect 200 (get person coupon)
  expect 204 (delete person path)
  expect 204 (put person other content)
  expect 204 (close person "2026-04")
  expect 409 (put person other content)
  expect 409 (delete person other)
  expect 204 (reopen person "2026-04")
  expect 204 (delete person other)
  expect 404 (get person other)

refusedCoupons :: Scenario
refusedCoupons person = do
  coupon <- couponOf <$> purchase person
  expect 422 (put person coupon (coffee "1" today 100 `with` ["items" .= ([] :: [Value])]))
  expect 400 (get person "/transactions/coupon-matches?total_cents=x&date=x")
  expect 400 (get person "/transactions/coupon-matches?total_cents=1&date=2026-04-15&key=%00")

couponFinds :: Scenario
couponFinds person = do
  identifier <- purchase person
  -- Income is never a purchase.
  record person (entry "Salário" "outro" "entrada" 100 today)
  found <- matches "1" "2026-04-13"
  found ./ "recorded" @?= Null
  each "similar" "id" found @?= [String identifier]
  far <- matches "1" "2026-05-13"
  far ./ "similar" @?= Array mempty
  expect 204 (put person (couponOf identifier) (coffee "1" today 100))
  recorded <- matches "1" today
  recorded ./ "recorded.id" @?= String identifier
  -- It already has a coupon.
  other <- matches "2" today
  other ./ "similar" @?= Array mempty
 where
  matches digit day =
    jsonOf . get person $
      "/transactions/coupon-matches?total_cents=100&date=" <> day <> "&key=" <> Text.replicate 44 digit

official :: Text -> Int -> Value
official name change = object ["month" .= name, "change_bp" .= change]

prices :: Scenario
prices person = do
  for_ [("1", "2026-03-01", 2_000), ("2", today, 2_600), ("3", "2024-03-01", 1)] $ \(digit, day, price) ->
    purchase person >>= \identifier -> expect 204 (put person (couponOf identifier) (coffee digit day price))
  removed <- purchase person
  expect 204 (put person (couponOf removed) (coffee "4" "2026-02-01" 1))
  expect 204 (delete person ("/transactions/" <> removed))
  known <- jsonOf (get person "/transactions/prices")
  known ./ "basket"
    @?= object
      [ "count" .= number 1
      , "before_cents" .= number 2_000
      , "now_cents" .= number 2_600
      , "change_bp" .= number 3_000
      ]
  few <- jsonOf (post person "/transactions/inflation" (object ["index" .= [official "2026-04" 50]]))
  (few ./ "count", few ./ "basket") @?= (Number 1, Null)
  wrong <-
    codeOf (post person "/transactions/inflation" (object ["index" .= [official "2026-04" 99_999]]))
  wrong @?= (422, Just "invalid_value")
  let wanted name =
        object ["description" .= (name :: Text), "unit" .= ("UN" :: Text), "quantity_e4" .= number 20_000]
      listOf items = object ["items" .= items, "trip_cost_cents" .= number 500]
  shopping <-
    jsonOf (post person "/transactions/shopping" (listOf [wanted "cafe 500G", wanted "Chá"]))
  shopping ./ "plans.0.total_cents" @?= Number 5_700
  shopping ./ "plans.0.lines.0.price.date" @?= String today
  shopping ./ "unknown.0.description" @?= String "Chá"
  refused <- codeOf (post person "/transactions/shopping" (listOf ([] :: [Value])))
  refused @?= (422, Just "invalid_value")
  backup <- bodyOf (get person "/backup")
  other <- another person
  expect 204 (sendFile other "PUT" "/backup" backup)
  bodyOf (get other "/backup") >>= (@?= backup)
  jsonOf (get other "/transactions/prices") >>= (@?= known)
