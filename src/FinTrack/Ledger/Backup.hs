-- | Everything that the ledger keeps about an owner. Restoring a backup brings back exactly
-- the state it was taken from.
module FinTrack.Ledger.Backup
  ( Backup (..)
  , BackupTransaction (..)
  , RecurringLink (..)
  , EntryCoupon (..)
  , Draft
  , check
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withText, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.ByteString.Base64 qualified as Base64
import Data.Either (fromLeft, fromRight)
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category (..), Info (..), builtins, customKey)
import FinTrack.Ledger.Account
  ( Account (..)
  , Transfer (..)
  , TransferDetails (..)
  , TransferDraft
  , checkTransfer
  , transferFields
  )
import FinTrack.Ledger.Account qualified as Account
import FinTrack.Ledger.Archive (Archive (..), Origin (..))
import FinTrack.Ledger.Category (Label (..), OwnedCategory (..))
import FinTrack.Ledger.Category qualified as Category
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Coupon (AccessKey, Coupon (..), couponFields, couponPairs)
import FinTrack.Ledger.Coupon qualified as Coupon
import FinTrack.Ledger.Entry
  ( Entry (..)
  , Installment (..)
  , Transaction (..)
  , entryFields
  , transactionPairs
  )
import FinTrack.Ledger.Entry qualified as Entry
import FinTrack.Ledger.Receipt (Receipt (..), formatOf, maximumBytes, maximumBytesOfOwner)
import FinTrack.Ledger.Recurring (Recurring (..), recurringFields)
import FinTrack.Ledger.Recurring qualified as Recurring
import FinTrack.Service.Fields qualified as Fields

-- | A backup whose every item is valid, and refers to others of the same backup.
data Backup = Backup
  { categories :: [OwnedCategory]
  , recurring :: [Recurring]
  , accounts :: [Account]
  , transfers :: [Transfer]
  , archives :: [Archive]
  , transactions :: [BackupTransaction]
  , receipts :: [Receipt]
  , coupons :: [EntryCoupon]
  }
  deriving stock (Eq, Show)

-- | An entry with every link it has.
data BackupTransaction = BackupTransaction
  { transaction :: Transaction
  , archive :: Maybe UUID
  , recurring :: Maybe RecurringLink
  }
  deriving stock (Eq, Show)

-- | The recurring entry that created an entry, and the month it was for.
data RecurringLink = RecurringLink
  { identifier :: UUID
  , month :: Month
  }
  deriving stock (Eq, Show)

-- | A coupon and the entry that it belongs to.
data EntryCoupon = EntryCoupon
  { transaction :: UUID
  , coupon :: Coupon
  }
  deriving stock (Eq, Show)

-- | A backup as it came, before any check.
data Draft = Draft
  { categories :: [CategoryDraft]
  , recurring :: [RecurringDraft]
  , accounts :: [AccountDraft]
  , transfers :: [TransferItem]
  , archives :: [ArchiveDraft]
  , transactions :: [TransactionDraft]
  , receipts :: [ReceiptDraft]
  , coupons :: [CouponDraft]
  }

data CategoryDraft = CategoryDraft
  { category :: Maybe Category
  , label :: Label
  , isIncome :: Bool
  , isRemoved :: Bool
  }

data RecurringDraft = RecurringDraft
  { identifier :: Maybe UUID
  , details :: Recurring.Draft
  , lastMonth :: Maybe Month
  , applied :: [Month]
  , first :: Maybe Month
  }

data AccountDraft = AccountDraft
  { identifier :: Maybe UUID
  , details :: Account.Details
  , isRemoved :: Bool
  }

data TransferItem = TransferItem
  { identifier :: Maybe UUID
  , details :: TransferDraft
  }

data ArchiveDraft = ArchiveDraft
  { identifier :: Maybe UUID
  , name :: Text
  , origin :: Maybe Origin
  , month :: Maybe Month
  , registeredOn :: Maybe Date
  }

data TransactionDraft = TransactionDraft
  { identifier :: Maybe UUID
  , entry :: Entry.Draft
  , installment :: Maybe Installment
  , hasReceipt :: Bool
  , hasCoupon :: Bool
  , archive :: Maybe UUID
  , recurring :: Maybe UUID
  , recurringMonth :: Maybe Month
  }

data ReceiptDraft = ReceiptDraft
  { transaction :: Maybe UUID
  , content :: ByteString
  }

data CouponDraft = CouponDraft
  { transaction :: Maybe UUID
  , coupon :: Coupon.Draft
  }

-- | Checks every item, and every link between them.
check
  :: Date
  -- ^ any day: the rules of a recurring entry ask for one
  -> Draft
  -> Either [Text] Backup
  -- ^ the place of each invalid item, such as @transactions[3]@, or the backup
check anyDay draft = case broken of
  [] ->
    Backup
      <$> categories
      <*> recurring
      <*> accounts
      <*> transfers
      <*> archives
      <*> transactions
      <*> receipts
      <*> coupons
  _ -> Left broken
 where
  broken =
    failuresOf categories
      <> failuresOf accounts
      <> failuresOf transfers
      <> failuresOf archives
      <> failuresOf recurring
      <> failuresOf transactions
      <> failuresOf receipts
      <> failuresOf coupons
  categories = distinct "categories" (.info.category) (map checkCategory draft.categories)
  accounts = distinct "accounts" (.identifier) (map checkAccount draft.accounts)
  transfers = Check.checkAll "transfers" (map (checkTransferItem links) draft.transfers)
  archives = checkArchives draft.archives
  recurring = Check.checkAll "recurring" (map (checkRecurring anyDay links) draft.recurring)
  transactions = Check.checkAll "transactions" (map (checkTransaction links) draft.transactions)
  receipts = checkReceipts links draft.receipts
  coupons = checkCoupons links draft.coupons
  links =
    Links
      { categories = Set.fromList (map (.category) builtins <> map (.info.category) (validOf categories))
      , accounts = Set.fromList (map (.identifier) (validOf accounts))
      , archives = Map.fromList [(one.identifier, one) | one <- validOf archives]
      , closedMonths = Set.fromList [month | Archive{month = Just month} <- validOf archives]
      , transactions =
          Set.fromList [identifier | TransactionDraft{identifier = Just identifier} <- draft.transactions]
      }

failuresOf :: Either [Text] a -> [Text]
failuresOf = fromLeft []

-- | An invalid list already refuses the backup: what refers to it is not judged by what is
-- missing from it.
validOf :: Either [Text] [a] -> [a]
validOf = fromRight []

-- | What an item may refer to.
data Links = Links
  { categories :: Set Category
  , accounts :: Set UUID
  , archives :: Map UUID Archive
  , closedMonths :: Set Month
  , transactions :: Set UUID
  }

-- | Refuses an item whose key repeats.
distinct :: (Ord key) => Text -> (item -> key) -> [Maybe item] -> Either [Text] [item]
distinct list keyOf = Check.checkAll list . snd . mapAccumL step Set.empty
 where
  step seen = \case
    Just item | keyOf item `Set.notMember` seen -> (Set.insert (keyOf item) seen, Just item)
    _ -> (seen, Nothing)

valid :: Either [Text] a -> Maybe a
valid = either (const Nothing) Just

checkCategory :: CategoryDraft -> Maybe OwnedCategory
checkCategory draft = do
  category <- draft.category
  _ <- customKey category
  label <- valid (Category.check draft.label)
  pure
    OwnedCategory
      { info = Info{category, label = label.name, icon = label.icon, isIncome = draft.isIncome}
      , isRemoved = draft.isRemoved
      }

checkAccount :: AccountDraft -> Maybe Account
checkAccount draft = do
  identifier <- draft.identifier
  details <- valid (Account.check draft.details)
  pure Account{identifier, details, isRemoved = draft.isRemoved}

checkTransferItem :: Links -> TransferItem -> Maybe Transfer
checkTransferItem links draft = do
  identifier <- draft.identifier
  details <- valid (checkTransfer draft.details)
  if details.from `Set.member` links.accounts && details.to `Set.member` links.accounts
    then Just Transfer{identifier, details}
    else Nothing

checkArchives :: [ArchiveDraft] -> Either [Text] [Archive]
checkArchives drafts = distinct "archives" (.identifier) (snd (mapAccumL step Set.empty (map checkArchive drafts)))
 where
  -- A month is closed only once.
  step closed = \case
    Just archive | maybe False (`Set.member` closed) archive.month -> (closed, Nothing)
    checked -> (maybe closed (`Set.insert` closed) (checked >>= (.month)), checked)

checkArchive :: ArchiveDraft -> Maybe Archive
checkArchive draft = case (draft.origin, draft.month) of
  (Just Closing, Just _) -> named
  (Just Import, Nothing) -> named
  _ -> Nothing
 where
  named
    | Text.null draft.name || Text.any (== '\0') draft.name = Nothing
    | otherwise =
        Archive
          <$> draft.identifier
          <*> Just draft.name
          <*> draft.origin
          <*> Just draft.month
          <*> draft.registeredOn

checkRecurring :: Date -> Links -> RecurringDraft -> Maybe Recurring
checkRecurring anyDay links draft = do
  identifier <- draft.identifier
  details <- valid (Recurring.check anyDay draft.details)
  if hasPlace links details.category details.account
    then
      Just
        Recurring
          { identifier
          , details
          , lastMonth = draft.lastMonth
          , applied = draft.applied
          , first = draft.first
          }
    else Nothing

hasPlace :: Links -> Category -> Maybe UUID -> Bool
hasPlace links category account =
  category `Set.member` links.categories && maybe True (`Set.member` links.accounts) account

checkTransaction :: Links -> TransactionDraft -> Maybe BackupTransaction
checkTransaction links draft = do
  identifier <- draft.identifier
  entry <- valid (Entry.check draft.entry)
  recurring <- case (draft.recurring, draft.recurringMonth) of
    (Just origin, Just month) -> Just (Just RecurringLink{identifier = origin, month})
    (Nothing, Nothing) -> Just Nothing
    _ -> Nothing
  let isValid =
        hasPlace links entry.category entry.account
          && maybe True isPlaced draft.installment
          && isWhereItsMonthIs links draft.archive (Calendar.monthOf entry.date)
      transaction =
        Transaction
          { identifier
          , entry
          , installment = draft.installment
          , isArchived = isJust draft.archive
          , hasReceipt = draft.hasReceipt
          , hasCoupon = draft.hasCoupon
          }
  if isValid then Just BackupTransaction{transaction, archive = draft.archive, recurring} else Nothing

isPlaced :: Installment -> Bool
isPlaced place = place.number >= 1 && place.number <= place.count && place.count <= largestCount
 where
  -- What the database keeps.
  largestCount = 2_147_483_647

-- | A closed month has no open entry.
isWhereItsMonthIs :: Links -> Maybe UUID -> Month -> Bool
isWhereItsMonthIs links archive month = case archive of
  Nothing -> month `Set.notMember` links.closedMonths
  Just identifier ->
    maybe False (\found -> maybe True (== month) found.month) (Map.lookup identifier links.archives)

checkReceipts :: Links -> [ReceiptDraft] -> Either [Text] [Receipt]
checkReceipts links drafts = distinct "receipts" (.transaction) (snd (mapAccumL step 0 drafts))
 where
  step bytes draft = (total, if total <= maximumBytesOfOwner then checkReceipt draft else Nothing)
   where
    total = bytes + Bytes.length draft.content
  checkReceipt draft = do
    transaction <- known links draft.transaction
    _ <- formatOf draft.content
    if Bytes.length draft.content <= maximumBytes
      then Just Receipt{transaction, content = draft.content}
      else Nothing

checkCoupons :: Links -> [CouponDraft] -> Either [Text] [EntryCoupon]
checkCoupons links drafts = distinct "coupons" (.transaction) (snd (mapAccumL step Set.empty (map checkCoupon drafts)))
 where
  step :: Set AccessKey -> Maybe EntryCoupon -> (Set AccessKey, Maybe EntryCoupon)
  step keys = \case
    Just one | one.coupon.key `Set.notMember` keys -> (Set.insert one.coupon.key keys, Just one)
    _ -> (keys, Nothing)
  checkCoupon draft = EntryCoupon <$> known links draft.transaction <*> valid (Coupon.check draft.coupon)

known :: Links -> Maybe UUID -> Maybe UUID
known links identifier = case identifier of
  Just found | found `Set.member` links.transactions -> Just found
  _ -> Nothing

instance ToJSON Backup where
  toJSON backup =
    object
      [ "categories" .= backup.categories
      , "recurring" .= backup.recurring
      , "accounts" .= backup.accounts
      , "transfers" .= backup.transfers
      , "archives" .= backup.archives
      , "transactions" .= backup.transactions
      , "receipts" .= backup.receipts
      , "coupons" .= backup.coupons
      ]

instance ToJSON BackupTransaction where
  toJSON one =
    object $
      transactionPairs one.transaction
        <> ["archive_id" .= archive | Just archive <- [one.archive]]
        <> concat
          [ ["recurring_id" .= link.identifier, "recurring_month" .= link.month]
          | Just link <- [one.recurring]
          ]

instance ToJSON EntryCoupon where
  toJSON one = object ("transaction_id" .= one.transaction : couponPairs one.coupon)

instance FromJSON Draft where
  parseJSON =
    Fields.record "Backup" $
      Draft
        <$> Fields.withDefault "categories" []
        <*> Fields.withDefault "recurring" []
        <*> Fields.withDefault "accounts" []
        <*> Fields.withDefault "transfers" []
        <*> Fields.withDefault "archives" []
        <*> Fields.withDefault "transactions" []
        <*> Fields.withDefault "receipts" []
        <*> Fields.withDefault "coupons" []

instance FromJSON CategoryDraft where
  parseJSON =
    Fields.record "Category" $
      CategoryDraft
        <$> Fields.optional "id"
        <*> (Label <$> Fields.withDefault "label" "" <*> Fields.withDefault "icon" "")
        <*> Fields.withDefault "income" False
        <*> Fields.withDefault "removed" False

instance FromJSON RecurringDraft where
  parseJSON =
    Fields.record "Recurring" $
      RecurringDraft
        <$> Check.link "id"
        <*> recurringFields
        <*> Fields.optional "last_month"
        <*> Fields.withDefault "applied_months" []
        <*> Fields.optional "first_month"

instance FromJSON AccountDraft where
  parseJSON =
    Fields.record "Account" $
      AccountDraft
        <$> Check.link "id"
        <*> Account.detailsFields
        <*> Fields.withDefault "removed" False

instance FromJSON TransferItem where
  parseJSON = Fields.record "Transfer" $ TransferItem <$> Check.link "id" <*> transferFields

instance FromJSON ArchiveDraft where
  parseJSON =
    Fields.record "Archive" $
      ArchiveDraft
        <$> Check.link "id"
        <*> Fields.withDefault "name" ""
        <*> Fields.optional "origin"
        <*> Fields.optional "month"
        <*> Fields.optional "registered_on"

instance FromJSON TransactionDraft where
  parseJSON =
    Fields.record "Transaction" $
      TransactionDraft
        <$> Check.link "id"
        <*> entryFields
        <*> Fields.optional "installment"
        <*> Fields.withDefault "has_receipt" False
        <*> Fields.withDefault "has_coupon" False
        <*> Fields.optional "archive_id"
        <*> Fields.optional "recurring_id"
        <*> Fields.optional "recurring_month"

instance FromJSON ReceiptDraft where
  parseJSON =
    Fields.record "Receipt" $
      ReceiptDraft <$> Check.link "transaction_id" <*> (maybe "" fileOf <$> Fields.optional "content")
   where
    fileOf (File content) = content

instance FromJSON CouponDraft where
  parseJSON = Fields.record "Coupon" $ CouponDraft <$> Check.link "transaction_id" <*> couponFields

-- | The content of a file, written as text in base 64.
newtype File = File ByteString

instance FromJSON File where
  parseJSON = withText "File" $ either fail (pure . File) . Base64.decode . encodeUtf8
