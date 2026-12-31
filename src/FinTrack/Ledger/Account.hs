-- | Accounts: where a person keeps money, and the transfers between them.
module FinTrack.Ledger.Account
  ( -- * Accounts
    Details (..)
  , check
  , detailsFields
  , Account (..)
  , AccountBalance (..)
  , statementCard
  , byName

    -- * Transfers
  , TransferDraft (..)
  , checkTransfer
  , TransferDetails (..)
  , Transfer (..)
  , transferFields
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Ledger.Card (Card, Position (..), cardFailures)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (Fields)
import FinTrack.Service.Fields qualified as Fields

-- | What a person writes about an account.
data Details = Details
  { name :: Text
  , initial :: Cents
  -- ^ what it had before its first entry, negative when the person owed the bank
  , card :: Maybe Card
  -- ^ present when the account is a credit card
  }
  deriving stock (Eq, Show)

-- | Accepts an account, without the spaces around its name. A failure has the names of the
-- invalid fields.
check :: Details -> Either [Text] Details
check details = case maybe [] cardFailures details.card <> invalid of
  [] -> Right details{name}
  fields -> Left fields
 where
  name = Text.strip details.name
  invalid =
    Check.failures
      [ ("name", Check.isText maximumName name)
      , ("initial_cents", Money.magnitude details.initial <= Money.maximumAmount)
      ]

maximumName :: Int
maximumName = 40

-- | An account that is recorded. A removed one still names old entries.
data Account = Account
  { identifier :: UUID
  , details :: Details
  , isRemoved :: Bool
  }
  deriving stock (Eq, Show)

-- | An account with what it has today.
data AccountBalance = AccountBalance
  { account :: Account
  , position :: Position
  }
  deriving stock (Eq, Show)

-- | The card whose statements pay the entries. A removed card has none: its entries go
-- back to being paid one by one.
statementCard :: Account -> Maybe Card
statementCard account
  | account.isRemoved = Nothing
  | otherwise = account.details.card

-- | Which account a name means, in lower case. A person who removes an account can create
-- it again with the same name: the current one then wins.
byName :: [Account] -> Map Text UUID
byName accounts =
  Map.fromListWith
    (\_ first -> first)
    [(nameOf account, account.identifier) | account <- current <> removed]
 where
  (removed, current) = partition (.isRemoved) accounts
  nameOf account = Text.toLower account.details.name

-- | What a person wrote about a transfer, before any check.
data TransferDraft = TransferDraft
  { from :: Maybe UUID
  , to :: Maybe UUID
  , amount :: Cents
  , date :: Maybe Date
  , note :: Text
  }

-- | Money that a person moves between two accounts of their own. It changes neither the
-- income nor the expenses of the month.
data TransferDetails = TransferDetails
  { from :: UUID
  , to :: UUID
  , amount :: Cents
  , date :: Date
  , note :: Text
  }
  deriving stock (Eq, Show)

-- | A transfer that is recorded.
data Transfer = Transfer
  { identifier :: UUID
  , details :: TransferDetails
  }
  deriving stock (Eq, Show)

-- | Accepts a transfer, without the spaces around its note. A failure has the names of the
-- invalid fields.
checkTransfer :: TransferDraft -> Either [Text] TransferDetails
checkTransfer draft = case (draft.from, draft.to, draft.date, invalid) of
  (Just from, Just to, Just date, []) -> Right TransferDetails{from, to, amount = draft.amount, date, note}
  _ -> Left invalid
 where
  note = Text.strip draft.note
  invalid =
    Check.failures
      [ ("from", isJust draft.from)
      , ("to", isJust draft.to && draft.to /= draft.from)
      , ("amount_cents", Check.isAmount draft.amount)
      , ("date", isJust draft.date)
      , ("note", Check.isOptionalText Check.maximumNote note)
      ]

-- | The fields of a transfer. What is absent stays empty, and 'checkTransfer' reports it.
transferFields :: Fields TransferDraft
transferFields =
  TransferDraft
    <$> Check.link "from"
    <*> Check.link "to"
    <*> Fields.withDefault "amount_cents" Money.zero
    <*> Fields.optional "date"
    <*> Fields.withDefault "note" ""

-- | The fields of an account. What is absent stays empty, and 'check' reports it.
detailsFields :: Fields Details
detailsFields =
  Details
    <$> Fields.withDefault "name" ""
    <*> Fields.withDefault "initial_cents" Money.zero
    <*> Fields.optional "card"

instance FromJSON Details where
  parseJSON = Fields.record "Account" detailsFields

accountPairs :: Account -> [Pair]
accountPairs account =
  [ "id" .= account.identifier
  , "name" .= account.details.name
  , "initial_cents" .= account.details.initial
  , "removed" .= account.isRemoved
  ]
    <> ["card" .= card | Just card <- [account.details.card]]

instance ToJSON Account where
  toJSON = object . accountPairs

instance ToJSON AccountBalance where
  toJSON known = object ("balance_cents" .= known.position.balance : accountPairs known.account)

instance FromJSON TransferDraft where
  parseJSON = Fields.record "Transfer" transferFields

instance ToJSON Transfer where
  toJSON transfer =
    object
      [ "id" .= transfer.identifier
      , "from" .= transfer.details.from
      , "to" .= transfer.details.to
      , "amount_cents" .= transfer.details.amount
      , "date" .= transfer.details.date
      , "note" .= transfer.details.note
      ]
