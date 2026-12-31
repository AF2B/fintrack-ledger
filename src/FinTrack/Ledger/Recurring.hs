-- | Entries that repeat every month.
module FinTrack.Ledger.Recurring
  ( Draft (..)
  , check
  , recurringFields
  , Details (..)
  , entryIn
  , Recurring (..)
  , hasStarted
  , isExpectedIn
  , summarize
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Either (fromLeft)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Direction (Direction)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Entry (..))
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Summary (Summary, summaryOf, totalOf)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (Fields)
import FinTrack.Service.Fields qualified as Fields

-- | What a person wrote about a recurring entry, before any check.
data Draft = Draft
  { description :: Text
  , category :: Maybe Category
  , direction :: Maybe Direction
  , amount :: Cents
  , note :: Text
  , account :: Maybe UUID
  , day :: Int
  }

-- | An entry that repeats every month.
data Details = Details
  { description :: Text
  , category :: Category
  , direction :: Direction
  , amount :: Cents
  , note :: Text
  , account :: Maybe UUID
  -- ^ the one of the entries it creates
  , day :: Int
  -- ^ a shorter month uses its last day
  }
  deriving stock (Eq, Show)

-- | Accepts a recurring entry, without the spaces around its texts.
check
  :: Date
  -- ^ any day: the rules of an entry ask for one
  -> Draft
  -> Either [Text] Details
  -- ^ the names of the invalid fields, or the entry
check anyDay draft = case (Entry.check entry, invalidDay) of
  (Right checked, []) ->
    Right
      Details
        { description = checked.description
        , category = checked.category
        , direction = checked.direction
        , amount = checked.amount
        , note = checked.note
        , account = checked.account
        , day = draft.day
        }
  (checked, _) -> Left (fromLeft [] checked <> invalidDay)
 where
  invalidDay = Check.failures [("day", draft.day >= 1 && draft.day <= 31)]
  entry =
    Entry.Draft
      { description = draft.description
      , category = draft.category
      , direction = draft.direction
      , amount = draft.amount
      , date = Just anyDay
      , note = draft.note
      , account = draft.account
      }

-- | The entry that a recurring one creates in a month.
entryIn :: Month -> Details -> Entry
entryIn month details =
  Entry
    { description = details.description
    , category = details.category
    , direction = details.direction
    , amount = details.amount
    , date = Calendar.dayIn month details.day
    , note = details.note
    , account = details.account
    }

-- | A recurring entry that is recorded.
data Recurring = Recurring
  { identifier :: UUID
  , details :: Details
  , lastMonth :: Maybe Month
  -- ^ the last month that received the entry
  , applied :: [Month]
  -- ^ every month that received the entry, in order
  , first :: Maybe Month
  -- ^ the month that the person decided to repeat from
  }
  deriving stock (Eq, Show)

-- | Whether a month is not before the one that the entry repeats from.
hasStarted :: Month -> Recurring -> Bool
hasStarted month recurring = maybe True (<= month) recurring.first

-- | Whether a month is still to receive the entry. Once applied, what a person changed or
-- deleted there stays that way.
isExpectedIn :: Month -> Recurring -> Bool
isExpectedIn month recurring = hasStarted month recurring && month `notElem` recurring.applied

-- | What every month has at least: each recurring entry comes once in it.
summarize :: [Recurring] -> Summary
summarize recurring = summaryOf (foldMap (\one -> totalOf one.details.direction one.details.amount) recurring)

-- | The fields of a recurring entry. What is absent stays empty, and 'check' reports it.
recurringFields :: Fields Draft
recurringFields =
  Draft
    <$> Fields.withDefault "description" ""
    <*> Fields.optional "category"
    <*> Fields.optional "direction"
    <*> Fields.withDefault "amount_cents" Money.zero
    <*> Fields.withDefault "note" ""
    <*> Check.link "account"
    <*> Fields.withDefault "day" 0

instance FromJSON Draft where
  parseJSON = Fields.record "Recurring" recurringFields

instance ToJSON Recurring where
  toJSON recurring =
    object $
      [ "id" .= recurring.identifier
      , "description" .= details.description
      , "category" .= details.category
      , "direction" .= details.direction
      , "amount_cents" .= details.amount
      , "note" .= details.note
      , "day" .= details.day
      , "last_month" .= recurring.lastMonth
      , "applied_months" .= recurring.applied
      ]
        <> ["account" .= account | Just account <- [details.account]]
        <> ["first_month" .= first | Just first <- [recurring.first]]
   where
    details = recurring.details
