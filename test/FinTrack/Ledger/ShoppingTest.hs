module FinTrack.Ledger.ShoppingTest (tests) where

import Data.Either (fromLeft)
import Data.List (sort)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Coupon (Coupon (..), Quantity (..), quantityScale)
import FinTrack.Ledger.Price (Price (..))
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Shopping
import FinTrack.Money qualified as Money
import Hedgehog (Gen, Property, assert, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "shopping list"
    [ testCase "two stores are worth it only when they pay for the trip" $ do
        let coupons =
              [ couponOf 1 market "2026-03-01" [itemOf "Café" 1 2_000, itemOf "Arroz" 1 3_000]
              , couponOf 2 corner "2026-03-10" [itemOf "Café" 1 2_600, itemOf "Arroz" 1 2_500]
              ]
            total trip = map (.stores) (plan (listOf trip [("Café", 1), ("Arroz", 1)]) coupons).plans
        total 499 @?= [[market, corner], [market]]
        -- Both cost the same: one trip is better.
        total 500 @?= [[market]]
    , testCase "the latest price of each store counts" $ do
        let coupons =
              [ couponOf 1 market "2026-01-10" [itemOf "Café" 1 1_000]
              , couponOf 2 market "2026-03-10" [itemOf "CAFÉ" 1 2_000]
              , couponOf 3 corner "2026-02-10" [itemOf "café" 1 1_500]
              ]
            found = (plan (listOf 0 [("cafe", 2)]) coupons).plans
        [(line.price, line.cost) | one <- found, line <- one.lines]
          @?= [(Price{amount = cents 1_500, store = corner, date = date "2026-02-10"}, cents 3_000)]
    , testCase "leaving fewer items out is worth more than the price" $ do
        let coupons =
              [ couponOf 1 market "2026-03-01" [itemOf "Café" 1 100]
              , couponOf 2 corner "2026-03-10" [itemOf "Café" 1 900, itemOf "Arroz" 1 900]
              ]
            found = plan (listOf 5_000 [("Café", 1), ("Arroz", 1), ("Chá", 1)]) coupons
        map (.stores) found.plans @?= [[corner]]
        map (.description) found.unknown @?= ["Chá"]
    , testCase "a list that is not valid" $ do
        let refusal draft = fromLeft [] (check draft)
        refusal Draft{items = [], tripCost = cents (-1)} @?= ["items", "trip_cost_cents"]
        refusal
          Draft{items = [wantedOf ("Café", 1), wantedOf ("Café", 0), wantedOf (" ", 1)], tripCost = cents 0}
          @?= ["items[1]", "items[2]"]
    , testProperty "every itemOf is couponOf, missing or unknown, and the amounts add up" conserved
    , testProperty "no choice of stores is better" best
    ]

names, stores :: [Text]
names = ["Arroz", "Café", "Feijão", "Leite"]
stores = ["Mercado " <> Text.singleton letter | letter <- ['A' .. 'E']]

wantedOf :: (Text, Integer) -> Wanted
wantedOf (description, units) =
  Wanted{description, unit = "UN", quantity = Quantity (units * quantityScale)}

listOf :: Integer -> [(Text, Integer)] -> List
listOf trip items =
  either (error . Text.unpack . Text.unwords) id $
    check Draft{items = map wantedOf items, tripCost = cents trip}

genList :: Gen (Integer, [(Text, Integer)])
genList =
  (,)
    <$> Gen.integral (Range.linear 0 2_000)
    <*> Gen.list
      (Range.linear 1 6)
      ((,) <$> Gen.element ("Chá" : names) <*> Gen.integral (Range.linear 1 9))

genCoupons :: Gen [Coupon]
genCoupons = do
  purchases <-
    Gen.list (Range.linear 0 12) ((,,) <$> Gen.element stores <*> Gen.element names <*> genPrice)
  pure
    [ couponOf number store "2026-03-10" [itemOf name 1 price]
    | (number, (store, name, price)) <- zip [1 ..] purchases
    ]
 where
  genPrice = Gen.integral (Range.linear 1 5_000)

conserved :: Property
conserved = property $ do
  (trip, items) <- forAll genList
  coupons <- forAll genCoupons
  let found = plan (listOf trip items) coupons
      accounted one = map (.wanted) one.lines <> one.missing <> found.unknown
      inOrder = sort . map (\one -> (one.description, one.quantity))
  map (inOrder . accounted) found.plans === (inOrder (map wantedOf items) <$ found.plans)
  map (.total) found.plans
    === [ foldMap (.cost) one.lines <> Money.times (length one.stores) (cents trip)
        | one <- found.plans
        ]

-- | Compares with the purchase at each store alone, one by one.
best :: Property
best = property $ do
  (trip, items) <- forAll genList
  coupons <- forAll genCoupons
  store <- forAll (Gen.element stores)
  let list = listOf trip items
      every = plan list coupons
      alone = plan list [coupon | coupon <- coupons, coupon.store == store]
      unsold one = length one.unknown + maybe 0 (length . (.missing)) (listToMaybe one.plans)
      cost one = (unsold one, maybe (cents 0) (.total) (listToMaybe one.plans))
  assert (null alone.plans || cost every <= cost alone)
