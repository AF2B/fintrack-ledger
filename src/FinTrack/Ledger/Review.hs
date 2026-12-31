-- | Compares the entries of files with what a person already has, before anything is
-- recorded. Statements often overlap.
module FinTrack.Ledger.Review
  ( ReviewedEntry (..)
  , UnknownAccount (..)
  , reviewFiles
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (mapAccumL, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Calendar (addDays)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Account (Account (..), Details (..), byName)
import FinTrack.Ledger.Archive (ImportedFile (..))
import FinTrack.Ledger.Coupon (matchDays)
import FinTrack.Ledger.Entry (Entry (..), Transaction (..), entryPairs, inAccount, mayBeSameAccount)
import FinTrack.Ledger.Words (merchantOf)
import FinTrack.Money (Cents)

-- | An entry of a file, and what a person should know about it before recording it.
data ReviewedEntry = ReviewedEntry
  { entry :: Entry
  , repeats :: Maybe Text
  -- ^ the description of an entry that the person already has, with the same day, direction
  -- and amount. The day of a purchase with a coupon may be a few days away.
  , isClosed :: Bool
  -- ^ the month of the entry is closed: it cannot be recorded
  , unknown :: Maybe UnknownAccount
  -- ^ the account that the file names and the person does not have
  }
  deriving stock (Eq, Show)

-- | An account that only a file knows.
data UnknownAccount = UnknownAccount
  { name :: Text
  , note :: Text
  -- ^ the note of the entry once the account exists: it no longer has to keep the name
  }
  deriving stock (Eq, Show)

-- | What two records of the same movement have in common: the bank and the person rarely
-- describe it with the same words.
type Movement = (Date, Direction, Cents)

movementOf :: Entry -> Movement
movementOf entry = (entry.date, entry.direction, entry.amount)

-- | An entry that a line of a file may repeat.
data Known = Known
  { description :: Text
  , merchant :: Text
  , account :: Maybe UUID
  , hasCoupon :: Bool
  , lastFile :: Int
  -- ^ the last file that repeated the entry. A file repeats it only once: two coffees of the
  -- same price are two entries.
  }

type Seen = Map Movement [Known]

-- | Compares the entries of some files with what the person already has, and each file with
-- the ones before it.
reviewFiles
  :: [ImportedFile]
  -> [Transaction]
  -- ^ every entry of the months that the files touch, and of the ones around
  -> [Account]
  -- ^ every account of the person, the removed ones included
  -> [ReviewedEntry]
  -- ^ sorted by day
reviewFiles files stored accounts =
  sortOn (.entry.date) (concat (snd (mapAccumL reviewFile seen (zip [1 ..] files))))
 where
  closed = Set.fromList [Calendar.monthOf one.entry.date | one <- stored, one.isArchived]
  current = currentAccounts accounts
  -- Two recorded entries that are alike must keep their order.
  seen = foldl' (\known one -> remember one.hasCoupon (inCurrentAccount one.entry) known) Map.empty stored

  inCurrentAccount entry = inAccount ((\one -> Map.findWithDefault one one current) <$> entry.account) entry
  reviewFile known (number, file) = markRepeated number known (map (reviewed closed) file.entries)
  reviewed months entry =
    ReviewedEntry
      { entry
      , repeats = Nothing
      , isClosed = Calendar.monthOf entry.date `Set.member` months
      , unknown = Nothing
      }

-- | Which account a file means with the name of each one.
currentAccounts :: [Account] -> Map UUID UUID
currentAccounts accounts =
  Map.fromList
    [ (one.identifier, fromMaybe one.identifier (Map.lookup (Text.toLower one.details.name) names))
    | one <- accounts
    ]
 where
  names = byName accounts

-- | Marks the entries of one file. The ones that also have the same description are paired
-- first, so that each of the others is paired with what is left.
markRepeated
  :: Int
  -- ^ the number of the file, from 1
  -> Seen
  -- ^ the entries that they may repeat
  -> [ReviewedEntry]
  -> (Seen, [ReviewedEntry])
  -- ^ the new entries are added to the ones that the next file may repeat
markRepeated file seen entries = (foldl' rememberNew afterAll marked, marked)
 where
  (afterAll, marked) = foldl' pass (seen, entries) [sameStore, sameMovement, samePurchase]
  pass (known, items) candidatesOf = mapAccumL (markWith candidatesOf) known items
  markWith candidatesOf known item
    | isJust item.repeats = (known, item)
    | otherwise = case firstPair file known (candidatesOf item.entry) of
        Nothing -> (known, item)
        Just (description, after) -> (after, item{repeats = Just description})
  rememberNew known item
    | isJust item.repeats = known
    | otherwise = remember False item.entry known

-- | Where to look for what an entry repeats, and which candidate fits.
type Candidates = [(Movement, Known -> Bool)]

sameStore, sameMovement, samePurchase :: Entry -> Candidates
sameStore entry = [(movementOf entry, \known -> known.merchant == merchant && hasAccountOf entry known)]
 where
  merchant = merchantOf entry.description
sameMovement entry = [(movementOf entry, hasAccountOf entry)]
-- A coupon has the day of the purchase, and a bank may record it later: the closest day
-- comes first.
samePurchase entry =
  [ ((day, entry.direction, entry.amount), \known -> known.hasCoupon && hasAccountOf entry known)
  | distance <- [1 .. toInteger matchDays]
  , days <- [negate distance, distance]
  , Just day <- [Calendar.dateOf (addDays days (Calendar.toDay entry.date))]
  ]

hasAccountOf :: Entry -> Known -> Bool
hasAccountOf entry known = mayBeSameAccount known.account entry.account

-- | Takes the first candidate that the file has not repeated yet.
firstPair :: Int -> Seen -> Candidates -> Maybe (Text, Seen)
firstPair file seen = \case
  [] -> Nothing
  (movement, fits) : others -> case break isFree (Map.findWithDefault [] movement seen) of
    (_, []) -> firstPair file seen others
    (before, found : after) ->
      Just (found.description, Map.insert movement (before <> (found{lastFile = file} : after)) seen)
   where
    isFree known = known.lastFile /= file && fits known

remember :: Bool -> Entry -> Seen -> Seen
remember hasCoupon entry = Map.insertWith (flip (<>)) (movementOf entry) [known]
 where
  known =
    Known
      { description = entry.description
      , merchant = merchantOf entry.description
      , account = entry.account
      , hasCoupon
      , lastFile = 0
      }

instance ToJSON ReviewedEntry where
  toJSON reviewed =
    object $
      ("closed" .= reviewed.isClosed : entryPairs reviewed.entry)
        <> ["repeats" .= repeats | Just repeats <- [reviewed.repeats]]
        <> ["unknown_account" .= unknown | Just unknown <- [reviewed.unknown]]

instance ToJSON UnknownAccount where
  toJSON unknown = object ["name" .= unknown.name, "note" .= unknown.note]
