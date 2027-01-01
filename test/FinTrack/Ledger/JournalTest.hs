module FinTrack.Ledger.JournalTest (tests) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.UUID.Types (UUID)
import Data.Word (Word64)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Ledger.Journal
import FinTrack.Ledger.Month (MonthView (..), everything, viewMonth)
import FinTrack.Ledger.Sample
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

tests :: TestTree
tests =
  testGroup
    "journal"
    [ testProperty "the entries of any instant come back" everyInstant
    , testProperty "the differences turn a month into the later one" differencesAddUp
    , testCase "a page tells where the older actions are" $ do
        let found = pageOf 2 (date "2026-04-01") (map actionAt [9, 7, 4])
        (map (.place) found.actions, found.next) @?= ([9, 7], Just 7)
        (pageOf 3 (date "2026-04-01") (map actionAt [9, 7, 4])).next @?= Nothing
    ]
 where
  actionAt place =
    Action
      { identifier = key 1
      , place
      , at = UTCTime (fromGregorian 2026 4 1) 0
      , created = 1
      , changed = 0
      , removed = 0
      , isLast = True
      , examples = []
      }

-- | An entry becomes another one, or is removed.
type Step = (Word64, Maybe Entry)

type State = Map UUID Transaction

genSteps :: Gen [Step]
genSteps = Gen.list (Range.linear 0 30) ((,) <$> Gen.word64 (Range.linear 1 4) <*> Gen.maybe genEntry)
 where
  genEntry = do
    day <- Gen.element ["2026-03-31", "2026-04-01", "2026-04-30", "2026-05-01"]
    amount <- Gen.integral (Range.linear 1 3)
    pure (spent "x" "outro" amount day)

-- | Every state, from the empty one to the last.
statesOf :: [Step] -> [State]
statesOf = scanl after Map.empty
 where
  after state (one, entry) = Map.alter (const (recordedAs (key one) <$> entry)) (key one) state

-- | What the database keeps: the first change of each entry after a place.
pastFrom :: Int -> [Step] -> Past
pastFrom place steps =
  Past
    { existing = [one | (_, Just one) <- changes]
    , absent = [identifier | (identifier, was) <- changes, isNothing was]
    }
 where
  changes =
    Map.toList
      (Map.fromListWith (\_ first -> first) (drop place (zipWith change steps (statesOf steps))))
  change (one, _) state = (key one, Map.lookup (key one) state)

everyInstant :: Property
everyInstant = property $ do
  steps <- forAll genSteps
  place <- forAll (Gen.int (Range.linear 0 (length steps)))
  let states = statesOf steps
  Just (asOf (pastFrom place steps) (lastOf states)) === listToMaybe (drop place states)

differencesAddUp :: Property
differencesAddUp = property $ do
  steps <- forAll genSteps
  from <- forAll (Gen.int (Range.linear 0 (length steps)))
  to <- forAll (Gen.int (Range.linear from (length steps)))
  let april = month "2026-04"
      states = statesOf steps
      found =
        compareInstants
          (date "2026-01-01")
          april
          (Map.elems (lastOf states))
          (pastFrom from steps)
          (pastFrom to steps)
      viewAt place = viewMonth april everything (sortOn inOrder (inApril (stateAt place states)))
      inApril state = [one | one <- Map.elems state, isApril one.entry]
      isApril entry = Calendar.monthOf entry.date == april
      entriesAt place = Map.fromList [(one.identifier, one.entry) | one <- inApril (stateAt place states)]
      follow known one = Map.alter (const (inMonth one.after)) one.identifier known
      inMonth side = side >>= \entry -> if isApril entry then Just entry else Nothing
  found.before === viewAt from
  found.after === (viewAt to).summary
  foldl' follow (entriesAt from) found.differences === entriesAt to
 where
  inOrder one = (one.entry.date, one.identifier)

stateAt :: Int -> [State] -> State
stateAt place = fromMaybe Map.empty . listToMaybe . drop place

lastOf :: [State] -> State
lastOf = foldl' (\_ state -> state) Map.empty
