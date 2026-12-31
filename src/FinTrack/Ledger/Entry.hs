-- | Entries: income and expenses, as a person records them.
module FinTrack.Ledger.Entry
  ( -- * Entries
    Entry (..)
  , signedAmount
  , mayBeSameAccount
  , inAccount
  , paidOn
  , described

    -- * What a person writes
  , Draft (..)
  , check
  , entryFields

    -- * Recorded entries
  , Transaction (..)
  , Installment (..)
  , entryPairs
  , transactionPairs
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Category (Category)
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (Fields)
import FinTrack.Service.Fields qualified as Fields

-- | One movement of money.
data Entry = Entry
  { description :: Text
  , category :: Category
  , direction :: Direction
  , amount :: Cents
  , date :: Date
  , note :: Text
  , account :: Maybe UUID
  -- ^ where the money came from or went to
  }
  deriving stock (Eq, Ord, Show)

-- | The amount, negative for an expense.
signedAmount :: Entry -> Cents
signedAmount entry = case entry.direction of
  Income -> entry.amount
  Expense -> Money.negate entry.amount

-- | Whether two entries that are otherwise equal can be the same one. Without an account
-- on one of the sides, nothing tells them apart.
mayBeSameAccount :: Maybe UUID -> Maybe UUID -> Bool
mayBeSameAccount (Just left) (Just right) = left == right
mayBeSameAccount _ _ = True

-- | The same entry in another account.
inAccount :: Maybe UUID -> Entry -> Entry
inAccount account (Entry description category direction amount date note _) =
  Entry{description, category, direction, amount, date, note, account}

-- | The same entry with another amount, on another day.
paidOn :: Date -> Cents -> Entry -> Entry
paidOn date amount (Entry description category direction _ _ note account) =
  Entry{description, category, direction, amount, date, note, account}

-- | The same entry with another description.
described :: Text -> Entry -> Entry
described description (Entry _ category direction amount date note account) =
  Entry{description, category, direction, amount, date, note, account}

-- | What a person wrote about an entry, before any check.
data Draft = Draft
  { description :: Text
  , category :: Maybe Category
  , direction :: Maybe Direction
  , amount :: Cents
  , date :: Maybe Date
  , note :: Text
  , account :: Maybe UUID
  }

-- | Accepts an entry, without the spaces around its texts.
check
  :: Draft
  -> Either [Text] Entry
  -- ^ the names of the invalid fields, or the entry
check draft = case (draft.category, draft.direction, draft.date, invalid) of
  (Just category, Just direction, Just date, []) ->
    Right
      Entry
        { description
        , category
        , direction
        , amount = draft.amount
        , date
        , note
        , account = draft.account
        }
  _ -> Left invalid
 where
  description = Text.strip draft.description
  note = Text.strip draft.note
  invalid =
    Check.failures
      [ ("description", Check.isText Check.maximumDescription description)
      , ("note", Check.isOptionalText Check.maximumNote note)
      , ("category", isJust draft.category)
      , ("direction", isJust draft.direction)
      , ("amount_cents", Check.isAmount draft.amount)
      , ("date", isJust draft.date)
      ]

-- | The fields of an entry. What is absent stays empty, and 'check' reports it.
entryFields :: Fields Draft
entryFields =
  Draft
    <$> Fields.withDefault "description" ""
    <*> Fields.optional "category"
    <*> Fields.optional "direction"
    <*> Fields.withDefault "amount_cents" Money.zero
    <*> Fields.optional "date"
    <*> Fields.withDefault "note" ""
    <*> Check.link "account"

-- | An entry that is recorded.
data Transaction = Transaction
  { identifier :: UUID
  , entry :: Entry
  , installment :: Maybe Installment
  , isArchived :: Bool
  -- ^ it belongs to a closed month or to an imported file, and no longer changes
  , hasReceipt :: Bool
  -- ^ a file proves the entry
  , hasCoupon :: Bool
  -- ^ the items of the purchase are known
  }
  deriving stock (Eq, Show)

-- | The place of an entry in its plan.
data Installment = Installment
  { plan :: UUID
  , number :: Int
  , count :: Int
  }
  deriving stock (Eq, Show)

-- | The entry in JSON.
entryPairs :: Entry -> [Pair]
entryPairs entry =
  [ "description" .= entry.description
  , "category" .= entry.category
  , "direction" .= entry.direction
  , "amount_cents" .= entry.amount
  , "date" .= entry.date
  , "note" .= entry.note
  ]
    <> ["account" .= account | Just account <- [entry.account]]

-- | The recorded entry in JSON. What it does not have is left out.
transactionPairs :: Transaction -> [Pair]
transactionPairs transaction =
  "id" .= transaction.identifier
    : entryPairs transaction.entry
      <> ["installment" .= installment | Just installment <- [transaction.installment]]
      <> ["has_receipt" .= True | transaction.hasReceipt]
      <> ["has_coupon" .= True | transaction.hasCoupon]

instance ToJSON Entry where
  toJSON = object . entryPairs

instance ToJSON Transaction where
  toJSON = object . transactionPairs

instance ToJSON Installment where
  toJSON installment =
    object ["plan_id" .= installment.plan, "number" .= installment.number, "count" .= installment.count]

instance FromJSON Installment where
  parseJSON =
    Fields.record "Installment" $
      Installment <$> Fields.required "plan_id" <*> Fields.required "number" <*> Fields.required "count"
