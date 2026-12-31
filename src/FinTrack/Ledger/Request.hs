-- | The bodies that the service accepts, besides the ones that the rules define.
module FinTrack.Ledger.Request
  ( EntryContent (..)
  , Batch (..)
  , Selection (..)
  , CategoryChoice (..)
  , AccountChoice (..)
  , NewPlan (..)
  , NewRecurring (..)
  , AccountChosen (..)
  )
where

import Data.Aeson (FromJSON (..))
import Data.UUID.Types (UUID)
import FinTrack.Category (Category)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Month (AccountFilter (..))
import FinTrack.Ledger.Recurring (recurringFields)
import FinTrack.Ledger.Recurring qualified as Recurring
import FinTrack.Service.Fields qualified as Fields
import Web.HttpApiData (FromHttpApiData (..))

-- | What a person writes about an entry.
newtype EntryContent = EntryContent Entry.Draft

-- | Many entries to record at once.
newtype Batch = Batch [EntryContent]

-- | The entries that a person selected.
newtype Selection = Selection [UUID]

-- | The category of the selected entries.
data CategoryChoice = CategoryChoice
  { entries :: [UUID]
  , category :: Maybe Category
  }

-- | The account of the selected entries. Without one, they leave the one that they have.
data AccountChoice = AccountChoice
  { entries :: [UUID]
  , account :: Maybe UUID
  }

-- | An entry whose amount is the total of a plan.
data NewPlan = NewPlan
  { entry :: Entry.Draft
  , installments :: Int
  }

-- | A recurring entry, and the entry that the person decided to repeat.
data NewRecurring = NewRecurring
  { details :: Recurring.Draft
  , source :: Maybe UUID
  }

-- | The account that a filter names. The word @none@ asks for what is in no account.
newtype AccountChosen = AccountChosen AccountFilter

instance FromJSON EntryContent where
  parseJSON = Fields.record "Entry" (EntryContent <$> Entry.entryFields)

instance FromJSON Batch where
  parseJSON = Fields.record "Batch" (Batch <$> Fields.withDefault "entries" [])

instance FromJSON Selection where
  parseJSON = Fields.record "Selection" (Selection <$> Fields.withDefault "ids" [])

instance FromJSON CategoryChoice where
  parseJSON =
    Fields.record "CategoryChoice" $
      CategoryChoice <$> Fields.withDefault "ids" [] <*> Fields.optional "category"

instance FromJSON AccountChoice where
  parseJSON =
    Fields.record "AccountChoice" $
      AccountChoice <$> Fields.withDefault "ids" [] <*> Check.link "account"

instance FromJSON NewPlan where
  parseJSON =
    Fields.record "InstallmentPlan" $
      NewPlan <$> Entry.entryFields <*> Fields.withDefault "installments" 0

instance FromJSON NewRecurring where
  parseJSON = Fields.record "Recurring" (NewRecurring <$> recurringFields <*> Check.link "source")

instance FromHttpApiData AccountChosen where
  parseQueryParam = \case
    "none" -> Right (AccountChosen WithoutAccount)
    text -> AccountChosen . OnlyAccount <$> parseQueryParam text
