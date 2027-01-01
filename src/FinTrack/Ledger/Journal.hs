-- | How the entries were at another instant, and what changed since then.
module FinTrack.Ledger.Journal
  ( -- * Instants
    Past (..)
  , asOf
  , Comparison (..)
  , compareInstants

    -- * Actions
  , Action (..)
  , Difference (..)
  , Journal (..)
  , pageOf
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Set qualified as Set
import Data.Time.Clock (UTCTime)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Ledger.Month (MonthView (..), everything, viewMonth)
import FinTrack.Ledger.Summary (Summary)

-- | The entries that changed after an instant, as they were then.
data Past = Past
  { existing :: [Transaction]
  , absent :: [UUID]
  -- ^ the ones that did not exist yet
  }
  deriving stock (Eq, Show)

-- | The entries at an instant.
asOf
  :: Past
  -> Map UUID Transaction
  -- ^ the entries of now
  -> Map UUID Transaction
asOf past now = Map.union before (Map.withoutKeys now (Set.fromList past.absent))
 where
  before = Map.fromList [(one.identifier, one) | one <- past.existing]

-- | A month at two instants.
data Comparison = Comparison
  { knownSince :: Date
  -- ^ the first day that the journal knows
  , before :: MonthView
  , after :: Summary
  , differences :: [Difference]
  -- ^ what changed in the month between them
  }
  deriving stock (Eq, Show)

-- | An entry on both sides of a change. It has nothing where it did not exist.
data Difference = Difference
  { identifier :: UUID
  , before :: Maybe Entry
  , after :: Maybe Entry
  }
  deriving stock (Eq, Show)

-- | Compares a month at two instants. An entry that went to another month is a difference
-- of both.
compareInstants
  :: Date
  -- ^ the first day that the journal knows
  -> Month
  -> [Transaction]
  -- ^ the entries of the month now, and the ones of any month that changed since the first
  -- instant
  -> Past
  -- ^ since the first instant
  -> Past
  -- ^ since the second one
  -> Comparison
compareInstants knownSince month current first second =
  Comparison
    { knownSince
    , before = viewOf old
    , after = (viewOf new).summary
    , differences = sortOn dayOf (filter isOfMonth (catMaybes changed))
    }
 where
  now = Map.fromList [(one.identifier, one) | one <- current]
  old = asOf first now
  new = asOf second now
  viewOf = viewMonth month everything . sortOn inOrder . filter (isIn . (.entry)) . Map.elems
  inOrder one = (one.entry.date, one.identifier)
  isIn entry = Calendar.monthOf entry.date == month
  changed =
    [differenceOf one (Map.lookup one old) (Map.lookup one new) | one <- Map.keys (Map.union old new)]
  isOfMonth one = any isIn (sidesOf one)
  dayOf one = ((.date) <$> listToMaybe (sidesOf one), one.identifier)

-- | Nothing when both sides are the same.
differenceOf :: UUID -> Maybe Transaction -> Maybe Transaction -> Maybe Difference
differenceOf identifier old new
  | before == after = Nothing
  | otherwise = Just Difference{identifier, before, after}
 where
  before = (.entry) <$> old
  after = (.entry) <$> new

sidesOf :: Difference -> [Entry]
sidesOf difference = catMaybes [difference.before, difference.after]

-- | Everything that a person changed at once.
data Action = Action
  { identifier :: UUID
  , place :: Int
  -- ^ grows from one action to the next
  , at :: UTCTime
  , created :: Int
  , changed :: Int
  , removed :: Int
  , isLast :: Bool
  -- ^ no later action touched its entries, so it can be undone
  , examples :: [Difference]
  -- ^ some of its entries
  }
  deriving stock (Eq, Show)

-- | The actions of a person, a page at a time.
data Journal = Journal
  { knownSince :: Date
  , actions :: [Action]
  -- ^ the newest first
  , next :: Maybe Int
  -- ^ the place to ask for the older ones
  }
  deriving stock (Eq, Show)

-- | Puts a page together.
pageOf
  :: Int
  -- ^ how many actions a page has
  -> Date
  -- ^ the first day that the journal knows
  -> [Action]
  -- ^ one more than the page has, when there are older ones
  -> Journal
pageOf size knownSince found = Journal{knownSince, actions, next}
 where
  (actions, older) = splitAt size found
  next = if null older then Nothing else (.place) <$> listToMaybe (reverse actions)

instance ToJSON Comparison where
  toJSON comparison =
    object
      [ "known_since" .= comparison.knownSince
      , "before" .= comparison.before
      , "after" .= comparison.after
      , "differences" .= comparison.differences
      ]

instance ToJSON Difference where
  toJSON difference =
    object $
      ["id" .= difference.identifier]
        <> ["before" .= entry | Just entry <- [difference.before]]
        <> ["after" .= entry | Just entry <- [difference.after]]

instance ToJSON Journal where
  toJSON journal =
    object $
      ["known_since" .= journal.knownSince, "actions" .= journal.actions]
        <> ["next" .= next | Just next <- [journal.next]]

instance ToJSON Action where
  toJSON action =
    object
      [ "id" .= action.identifier
      , "at" .= action.at
      , "created" .= action.created
      , "changed" .= action.changed
      , "removed" .= action.removed
      , "can_undo" .= action.isLast
      , "entries" .= action.examples
      ]
