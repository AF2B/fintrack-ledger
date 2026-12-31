module FinTrack.Ledger.CardTest (tests) where

import Control.Monad (unless)
import Data.Foldable (for_)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Card
import FinTrack.Ledger.Entry (Transaction (..))
import FinTrack.Ledger.Month (Found (..))
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Sample
import FinTrack.Ledger.Summary (Totals (..))
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "cards"
    [ testCase "the statements around today" statementsOfACard
    , testCase "payments cover the oldest statement first" everyPayment
    , testCase "a purchase is in the statement that closes right after it" everyDayOfEveryCard
    , testCase "every entry is in the statement that counts it" everyEntryIsCounted
    , testCase "days of a card" $ do
        cardFailures Card{closingDay = 31, dueDay = 1} @?= []
        cardFailures Card{closingDay = 0, dueDay = 32} @?= ["closing_day", "due_day"]
    ]

statementsOfACard :: Assertion
statementsOfACard = do
  let found = statements Card{closingDay = 25, dueDay = 5} (date "2026-04-25") (owing 130) charges
  length found @?= 6
  map brief (take 3 found)
    @?= [ (date "2026-03-25", date "2026-04-05", True, 0, cents 0, cents 0)
        , (date "2026-04-25", date "2026-05-05", True, 1, cents 100, cents 100)
        , (date "2026-05-25", date "2026-06-05", False, 2, cents (-10), cents 0)
        ]
 where
  brief one = (one.closesOn, one.dueOn, one.closed, one.count, one.amount, one.remaining)
  charges =
    map
      chargeOf
      [ spent "last day" "outro" 100 "2026-04-24"
      , spent "closing day" "outro" 30 "2026-04-25"
      , earned "refund" "outro" 40 "2026-04-30"
      , spent "too old" "outro" 7 "2026-01-24"
      ]

owing :: Integer -> Position
owing amount = Position{balance = cents (-amount), scheduled = Money.zero}

-- | Goes through every payment that there can be: what is left always adds up to what is owed.
everyPayment :: Assertion
everyPayment =
  for_ [0 .. oldest + older + newer + open] $ \paid ->
    for_ [0, 7 .. oldest + older + newer + open] $ \scheduled -> do
      let position =
            Position{balance = cents (paid - oldest - older - newer - open), scheduled = cents scheduled}
          covered = paid + scheduled
      case statements Card{closingDay = 10, dueDay = 17} (date "2026-04-15") position charges of
        first : second : third : _ -> do
          first.carried @?= atLeastZero (oldest - covered)
          second.carried @?= cents 0
          first.remaining <> first.carried @?= atLeastZero (oldest + older - covered)
          first.remaining <> first.carried <> second.remaining
            @?= atLeastZero (oldest + older + newer - covered)
          first.remaining <> first.scheduled @?= atLeastZero (min older (oldest + older - paid))
          first.remaining <> first.scheduled <> second.remaining <> second.scheduled
            @?= atLeastZero (min (older + newer) (oldest + older + newer - paid))
          (third.amount, third.remaining, third.scheduled) @?= (cents (open + later), cents 0, cents 0)
        _ -> assertFailure "a card has six statements"
 where
  oldest = 11 -- from before the first statement
  older = 30
  newer = 50
  open = 20
  later = 7
  atLeastZero = cents . max 0 :: Integer -> Cents
  charges =
    map
      chargeOf
      [ spent "older" "outro" older "2026-03-05"
      , spent "newer" "outro" newer "2026-04-05"
      , spent "open" "outro" open "2026-04-12"
      , spent "after today" "outro" later "2026-04-20"
      ]

-- | Goes through every card that there can be, on days that cover a leap year.
everyDayOfEveryCard :: Assertion
everyDayOfEveryCard =
  for_ [Card{closingDay, dueDay} | closingDay <- [1 .. 31], dueDay <- [1 .. 31]] $ \card ->
    for_ (every 31 (drop card.dueDay days)) $ \day ->
      unless (isRight' card day) . assertFailure $ show (card, day)
 where
  days = onDays (4 * 365 + 1) (date "2027-01-01")
  every step items = [item | (item, 0) <- zip items (cycle [0 .. step - 1 :: Int])]

-- | Whether what was bought today is only in the open statement, and the dates are in order.
isRight' :: Card -> Date -> Bool
isRight' card day =
  map (.amount) found
    == [cents (if place == openPlace then 1 else 0) | place <- [0 .. length found - 1]]
    && map (.closed) found == [place < openPlace | place <- [0 .. length found - 1]]
    && all (\one -> one.dueOn >= one.closesOn) found
    && and
      (zipWith (\one next -> one.closesOn < next.closesOn && one.dueOn < next.dueOn) found (drop 1 found))
    && and [one.closesOn > day | one <- take 1 (drop openPlace found)]
    && widestFirst <= first
    && first <= Calendar.monthOf day
    && Calendar.monthOf day <= final
    && final <= widestLast
 where
  found = statements card day (owing 1) [Charge{date = day, amount = cents 1}]
  openPlace = 2
  (first, final) = window card day
  (widestFirst, widestLast) = windowOfAnyCard day

everyEntryIsCounted :: Assertion
everyEntryIsCounted =
  for_ [1 .. 31] $ \closingDay -> do
    let card = Card{closingDay, dueDay = 5}
        today = date "2026-03-15"
        (first, final) = window card today
        days = takeWhile ((<= final) . Calendar.monthOf) (onDays 400 (Calendar.dayIn first 1))
        entries = [recorded (onDay day (spent "x" "outro" 1 "2026-01-01")) | day <- days]
    for_ (statements card today (owing 0) (map (chargeOf . (.entry)) entries)) $ \statement ->
      case statementEntries card statement.closesOn entries of
        Right found -> (found.count, found.totals.expense) @?= (statement.count, statement.amount)
        Left refusal -> assertFailure (show refusal)
    fmap (.count) (statementEntries card (date "2026-03-01") entries)
      @?= if closingDay == 1 then Right 28 else Left NotFound
