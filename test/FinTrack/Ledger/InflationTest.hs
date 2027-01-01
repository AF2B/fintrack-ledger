module FinTrack.Ledger.InflationTest (tests) where

import Data.List (sortOn)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Coupon (Coupon)
import FinTrack.Ledger.Inflation
import FinTrack.Ledger.Sample
import FinTrack.Money (BasisPoints (..), Cents)
import FinTrack.Money qualified as Money
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "personal inflation"
    [ testCase "the basket beside the official index, and who weighs the most" basketAndIndex
    , testCase "few products tell nothing" $ do
        let found = measure none (take 8 (purchases [100, 100, 100, 100, 100]))
        found @?= Inflation{count = 4, basket = Nothing, products = []}
    , testCase "purchases that are close do not count" $ do
        let close =
              [ couponOf number market day [itemOf name 1 100 | name <- names]
              | (number, day) <- [(1, "2026-01-10"), (2, "2026-02-06")]
              ]
        (measure none close).count @?= 0
    , testCase "an index that does not reach the first purchase is not used" $
        officialOf (indexOf [("2026-03", 100)]) @?= Just Nothing
    , testCase "the index of the last months may not be out yet" $
        officialOf (indexOf [("2026-02", 100)]) @?= Just (Just (cents 505, "2026-02"))
    , testCase "an index that is not one" $ do
        check (Draft [MonthlyChange{month = month "2026-01", change = BasisPoints 10_001}])
          @?= Left ["index"]
        check (Draft (replicate 61 MonthlyChange{month = month "2026-01", change = BasisPoints 1}))
          @?= Left ["index"]
    , testProperty "what each product weighs adds up to the change of the basket" conserved
    , testProperty "an index that does not move leaves the cost as it was" still
    ]
 where
  officialOf index =
    fmap (fmap (\one -> (one.amount, Calendar.renderMonth one.until)) . (.official))
      . (.basket)
      $ measure index (purchases [100, 100, 100, 100, 100])

names :: [Text]
names = ["Arroz", "Café", "Feijão", "Leite", "Pão"]

-- | Each product costs R$ 1,00 in January, and these prices in March.
purchases :: [Integer] -> [Coupon]
purchases latest =
  concat
    [ [ couponOf (2 * number) market "2026-01-10" [itemOf name 1 100]
      , couponOf (2 * number + 1) corner "2026-03-10" [itemOf name 1 price]
      ]
    | (number, name, price) <- zip3 [1 ..] names latest
    ]

none :: Index
none = indexOf []

indexOf :: [(Text, Integer)] -> Index
indexOf known =
  either (error . Text.unpack . Text.unwords) id . check $
    Draft [MonthlyChange{month = month name, change = BasisPoints change} | (name, change) <- known]

basketAndIndex :: Assertion
basketAndIndex = do
  let index = indexOf [("2026-01", 5_000), ("2026-02", 1_000), ("2026-03", 1_000), ("2026-04", 5_000)]
      found = measure index (purchases [150, 110, 90, 200, 100])
  case found.basket of
    Nothing -> assertFailure "there are enough products"
    Just basket -> do
      (basket.before, basket.now) @?= (cents 500, cents 650)
      -- Only February and March are between the two purchases: 1.1 times 1.1.
      fmap (.amount) basket.official @?= Just (cents 605)
  map (.description) found.products @?= ["Leite", "Arroz", "Café", "Pão", "Feijão"]

genPrices :: Gen [Integer]
genPrices = Gen.list (Range.singleton (length names)) (Gen.integral (Range.exponential 1 100_000_000))

conserved :: Property
conserved = property $ do
  coupons <- forAll (Gen.shuffle . purchases =<< genPrices)
  let found = measure none coupons
  fmap (\basket -> less basket.now basket.before) found.basket
    === Just (foldMap (\one -> less one.now one.before) found.products)
  let weights = [less one.now one.before | one <- found.products]
  weights === sortOn Down weights
 where
  less :: Cents -> Cents -> Cents
  less one other = one <> Money.negate other

still :: Property
still = property $ do
  coupons <- forAll (purchases <$> genPrices)
  let index = indexOf [("2026-02", 0), ("2026-03", 0)]
      basket = (measure index coupons).basket
  fmap (fmap (.amount) . (.official)) basket === fmap (Just . (.before)) basket
