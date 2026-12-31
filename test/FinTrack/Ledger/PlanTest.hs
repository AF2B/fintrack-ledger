module FinTrack.Ledger.PlanTest (tests) where

import Data.Either (fromRight)
import Data.Foldable (for_)
import Data.Text (Text)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Entry (Entry (..), Installment (..), Transaction (..))
import FinTrack.Ledger.Plan
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Sample
import FinTrack.Money qualified as Money
import Hedgehog (Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "installments"
    [ testCase "the last one takes the cents that are left, and the day fits the month" $
        fmap (map (\one -> (one.amount, one.date))) (installments 3 (purchase 10_000 "2026-01-31"))
          @?= Right
            [ (cents 3_333, date "2026-01-31")
            , (cents 3_333, date "2026-02-28")
            , (cents 3_334, date "2026-03-31")
            ]
    , testCase "what cannot be divided" $ do
        for_ [-1, 0, 1, 121] $ \count ->
          installments count (purchase 100_000 "2026-01-01") @?= Left ["installments"]
        installments 3 (purchase 2 "2026-01-01") @?= Left ["amount_cents"]
        fmap length (installments 2 (purchase 100 "2200-11-30")) @?= Right 2
        installments 3 (purchase 100 "2200-11-30") @?= Left ["date"]
    , testProperty "the parts add up to the total" partsAddUp
    , testCase "an open plan" $ do
        let open = openPlans today (plan 1 60_000 "2026-02-10" 6 <> plan 2 20_000 "2026-01-10" 2)
        map
          (\one -> (one.identifier, one.paidCount, one.remainingCount, one.remaining, one.total, one.next))
          open.plans
          @?= [(key 1, 3, 3, cents 30_000, cents 60_000, month "2026-05")]
        open.committed @?= cents 30_000
        let long = openPlans today (plan 1 120_000 "2026-04-10" 12)
        (long.committed, long.committedSoon) @?= (cents 110_000, cents 30_000)
    , testCase "money that comes in is not a commitment" $ do
        let sale = [one{entry = one.entry{direction = Income}} | one <- plan 1 60_000 "2026-04-10" 6]
            open = openPlans today (sale <> plan 2 20_000 "2026-04-10" 2)
        (length open.plans, open.committed, open.committedSoon) @?= (2, cents 10_000, cents 10_000)
    , testCase "a deleted installment is not a paid one" $
        for_ deletions $ \(deleted, paid, remaining) -> do
          let kept = [one | one <- plan 1 100_000 "2026-02-10" 10, numberOf one `notElem` map Just deleted]
          map (\one -> (one.paidCount, one.remainingCount)) (openPlans today kept).plans
            @?= [(paid, remaining)]
    , testCase "a closed month keeps its installment" $ do
        let members =
              [one{isArchived = numberOf one == Just 2} | one <- plan 1 60_000 "2026-04-10" 6]
            open = openPlans today members
        (map (.remainingCount) open.plans, open.committed) @?= ([4], cents 40_000)
        fmap (.paid.entry.amount) (settle today members) @?= Right (cents 50_000)
    , testCase "a plan that is settled" $ do
        settled "2026-03-20" @?= Right (Just 2, cents 20_000, "Compra [QUITADO]", 1)
        settled "2026-01-05" @?= Right (Just 1, cents 30_000, "Compra [QUITADO]", 2)
        settled "2026-04-30" @?= Left NothingAhead
    , testCase "nobody pays at once more than an entry can have" $ do
        let members = plan 1 300 "2026-02-10" 3
            large =
              [ if numberOf one == Just 2
                  then one{entry = costing (Money.subtract (cents 100) Money.maximumAmount) one.entry}
                  else one
              | one <- members
              ]
        fmap (.paid.entry.amount) (settle (date "2026-02-20") (drop 1 large)) @?= Right Money.maximumAmount
        fmap (.paid.entry.amount) (settle (date "2026-02-20") large) @?= Left (Invalid ["amount_cents"])
    , testCase "the next installment is paid before its time" $ do
        let members = plan 1 30_000 "2026-02-10" 3
            described one = (one.identifier, one.entry.date, one.entry.description)
        fmap described (anticipate (date "2026-02-20") Nothing members)
          @?= Right (key 2, date "2026-02-20", "Compra [ANTECIPADA]")
        fmap described (anticipate (date "2026-02-20") (Just 2) members)
          @?= Right (key 2, date "2026-02-20", "Compra [ANTECIPADA]")
        fmap described (anticipate (date "2026-02-20") (Just 3) members) @?= Left PlanChanged
        fmap described (anticipate (date "2026-04-01") Nothing members) @?= Left NothingAhead
    , testProperty "a settled plan costs the same" settledCostsTheSame
    ]
 where
  today = date "2026-04-15"
  -- Which ones were deleted, and how many look paid and to be paid.
  deletions = [([], 3, 7), ([10], 3, 6), ([5, 7], 3, 5), ([1], 3, 7)] :: [([Int], Int, Int)]
  settled day = do
    settlement <- settle (date day) (plan 1 30_000 "2026-02-10" 3)
    pure
      ( numberFrom settlement.paid
      , settlement.paid.entry.amount
      , settlement.paid.entry.description
      , length settlement.removed
      )
  numberFrom one = lookup one.identifier [(key number, fromIntegral number :: Int) | number <- [1 .. 3]]

numberOf :: Transaction -> Maybe Int
numberOf = fmap (.number) . (.installment)

purchase :: Integer -> Text -> Entry
purchase = spent "Compra" "outro"

-- | A recorded plan. The identifier of each member is its number.
plan :: Int -> Integer -> Text -> Int -> [Transaction]
plan identifier amount day count =
  [ (recordedAs (key (fromIntegral number)) entry)
      { installment = Just Installment{plan = key (fromIntegral identifier), number, count}
      }
  | (number, entry) <- zip [1 ..] (fromRight [] (installments count (purchase amount day)))
  ]

partsAddUp :: Property
partsAddUp = property $ do
  count <- forAll (Gen.int (Range.linear 2 120))
  amount <- forAll (Gen.integral (Range.exponential (toInteger count) 100_000_000))
  let parts = fromRight [] (installments count (purchase amount "2026-01-31"))
  length parts === count
  Money.total (map (.amount) parts) === cents amount

settledCostsTheSame :: Property
settledCostsTheSame = property $ do
  count <- forAll (Gen.int (Range.linear 2 120))
  amount <- forAll (Gen.integral (Range.exponential (toInteger count) 100_000_000))
  shift <- forAll (Gen.int (Range.linear (-3) 125))
  let members = plan 1 amount "2026-01-31" count
  case settle (Calendar.addMonthsToDate shift (date "2026-01-31")) members of
    Left refusal -> refusal === NothingAhead
    Right settlement -> do
      let gone = settlement.paid.identifier : settlement.removed
          kept = [one.entry.amount | one <- members, one.identifier `notElem` gone]
      Money.total (settlement.paid.entry.amount : kept) === cents amount
