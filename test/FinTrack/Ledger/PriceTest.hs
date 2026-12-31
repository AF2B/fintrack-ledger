module FinTrack.Ledger.PriceTest (tests) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Coupon
  ( AccessKey
  , Coupon (..)
  , Item (..)
  , Quantity (..)
  , check
  , parseKey
  , quantityScale
  )
import FinTrack.Ledger.Coupon qualified as Draft (Draft (..))
import FinTrack.Ledger.Price
import FinTrack.Ledger.Receipt qualified as Receipt
import FinTrack.Ledger.Sample
import FinTrack.Money qualified as Money
import Hedgehog (Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "purchases"
    [ testCase "prices are followed from store to store" followedPrices
    , testCase "the quantities of the last day add up" $ do
        let prices =
              comparePrices
                [ bought 1 market "2026-01-10" [item "Leite" 9 400]
                , bought 2 market "2026-02-10" [item "Leite" 1 500, item "Leite" 2 500]
                ]
        map (.days) prices.products @?= [2]
        prices.basket @?= Basket{count = 1, before = cents 1_200, now = cents 1_500}
    , testCase "a comparison needs two days" $ do
        let prices = comparePrices [bought 1 market "2026-01-10" [item "Leite" 1 400, item "Leite" 1 500]]
        length prices.products @?= 1
        prices.basket @?= Basket{count = 0, before = cents 0, now = cents 0}
    , testProperty "the order of the coupons changes nothing" orderDoesNotMatter
    , testCase "a coupon that is not valid" $ do
        fmap (.store) (check draft) @?= Right market
        for_
          [ ("access_key", draft{Draft.key = "123"})
          , ("store", draft{Draft.store = " "})
          , ("date", draft{Draft.date = Nothing})
          , ("total_cents", draft{Draft.total = Money.zero})
          , ("items", draft{Draft.items = []})
          , ("items[0]", draft{Draft.items = [item "Café" 0 2_600]})
          ]
          $ \(field, invalid) -> fmap (.store) (check invalid) @?= Left [field]
    , testCase "a receipt is a picture or a PDF" $ do
        for_ receipts $ \(content, format) ->
          fmap Receipt.mediaType (Receipt.formatOf content) @?= Just format
        for_
          [ ""
          , "text"
          , "<html><script>alert(1)</script>"
          , "<svg onload='x'/>"
          , "GIF89a"
          , "RIFF"
          , "RIFF\x10\0\0\0WAVE"
          , " %PDF-1.7"
          ]
          $ \content -> Receipt.check content @?= Left ["receipt"]
    ]
 where
  draft =
    Draft.Draft
      { key = Text.replicate 44 "1"
      , store = market
      , date = Just (date "2026-04-10")
      , total = cents 2_600
      , items = [item "Café" 1 2_600]
      }

receipts :: [(ByteString, ByteString)]
receipts =
  [ ("\xff\xd8\xff\xe0 picture", "image/jpeg")
  , ("\x89PNG\r\n\x1a\n picture", "image/png")
  , ("RIFF\x10\0\0\0WEBPVP8 ", "image/webp")
  , ("%PDF-1.7 page", "application/pdf")
  ]

market, corner :: Text
market = "Mercado Azul"
corner = "Mercado Verde"

bought :: Int -> Text -> Text -> [Item] -> Coupon
bought number store day items = Coupon{key = keyOf number, store, date = date day, total = cents 1, items}

keyOf :: Int -> AccessKey
keyOf number = fromMaybe (error "the key of a test") (parseKey (Text.justifyRight 44 '0' (Text.show number)))

item :: Text -> Integer -> Integer -> Item
item description units price =
  Item
    { description
    , code = ""
    , quantity = Quantity (units * quantityScale)
    , unit = "UN"
    , unitPrice = cents price
    , total = cents price
    }

followedPrices :: IO ()
followedPrices = do
  let prices =
        comparePrices
          [ bought 3 market "2026-04-10" [item "CAFE  500G" 2 2_600, item "Arroz" 1 3_000]
          , bought 1 market "2026-01-10" [item "Café 500g" 1 2_000, item "Sacola" 1 0]
          , bought 2 corner "2026-02-10" [item "café 500g" 1 2_400]
          ]
  case prices.products of
    [coffee, _] ->
      coffee
        @?= Product
          { description = "Café 500g"
          , unit = "UN"
          , days = 3
          , first = Price{amount = cents 2_000, store = market, date = date "2026-01-10"}
          , latest = Price{amount = cents 2_600, store = market, date = date "2026-04-10"}
          , -- The old price of the same store is gone.
            cheapest = Price{amount = cents 2_400, store = corner, date = date "2026-02-10"}
          }
    -- What came for free has no price.
    others -> assertFailure (show others)
  prices.basket @?= Basket{count = 1, before = cents 4_000, now = cents 5_200}

orderDoesNotMatter :: Property
orderDoesNotMatter = property $ do
  price <- forAll (Gen.integral (Range.exponential 1 100_000_000))
  units <- forAll (Gen.integral (Range.linear 1 1_000))
  let coupons =
        [ bought 1 market "2026-01-10" [item "Arroz" units price, item "Leite" units price]
        , bought 2 corner "2026-02-10" [item "Arroz" units price]
        , bought 3 market "2026-03-10" [item "Arroz" units price, item "Leite" units price]
        ]
      prices = comparePrices coupons
  prices.basket.before === prices.basket.now
  shuffled <- forAll (Gen.shuffle coupons)
  comparePrices shuffled === prices
