-- | Fiscal coupons: what was bought with an entry, as the store declared it.
module FinTrack.Ledger.Coupon
  ( -- * Coupons
    Coupon (..)
  , Item (..)
  , Quantity (..)
  , quantityScale
  , maximumQuantity
  , couponPairs

    -- * What comes from outside
  , Draft (..)
  , check
  , couponFields
  , AccessKey
  , keyText
  , parseKey

    -- * The entry of a coupon
  , Match (..)
  , matchDays
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Aeson.Types (Pair)
import Data.Char (isAsciiUpper, isDigit)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Calendar (Date)
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Entry (Transaction)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (Fields)
import FinTrack.Service.Fields qualified as Fields
import Web.HttpApiData (FromHttpApiData (..))

-- | What identifies a purchase in the whole country: 44 letters and digits.
newtype AccessKey = AccessKey Text
  deriving stock (Show)
  deriving newtype (Eq, Ord, ToJSON)

-- | The key as it is printed.
keyText :: AccessKey -> Text
keyText (AccessKey text) = text

-- | Reads an access key.
parseKey :: Text -> Maybe AccessKey
parseKey text
  | Text.length text == 44 && Text.all isKeyLetter text = Just (AccessKey text)
  | otherwise = Nothing
 where
  isKeyLetter letter = isDigit letter || isAsciiUpper letter

-- | How much was bought, in ten-thousandths of the unit.
newtype Quantity = Quantity Integer
  deriving stock (Show)
  deriving newtype (Eq, Ord, FromJSON, ToJSON)

-- | How many ten-thousandths a unit has.
quantityScale :: Integer
quantityScale = 10_000

-- | The largest quantity: a hundred thousand units.
maximumQuantity :: Quantity
maximumQuantity = Quantity (100_000 * quantityScale)

-- | What was bought at once.
data Coupon = Coupon
  { key :: AccessKey
  , store :: Text
  , date :: Date
  , total :: Cents
  , items :: [Item]
  }
  deriving stock (Eq, Show)

-- | A line of a coupon.
data Item = Item
  { description :: Text
  , code :: Text
  , quantity :: Quantity
  , unit :: Text
  , unitPrice :: Cents
  -- ^ zero for what came for free
  , total :: Cents
  }
  deriving stock (Eq, Show)

-- | A coupon before any check.
data Draft = Draft
  { key :: Text
  , store :: Text
  , date :: Maybe Date
  , total :: Cents
  , items :: [Item]
  }

-- | Accepts a coupon.
check
  :: Draft
  -> Either [Text] Coupon
  -- ^ the names of the invalid fields and items, such as @items[2]@, or the coupon
check draft = case (parseKey draft.key, draft.date, invalid) of
  (Just key, Just date, []) ->
    Right Coupon{key, store = draft.store, date, total = draft.total, items = draft.items}
  _ -> Left invalid
 where
  invalid =
    Check.failures $
      [ ("access_key", isJust (parseKey draft.key))
      , ("store", Check.isText Check.maximumDescription (Text.strip draft.store))
      , ("date", isJust draft.date)
      , ("total_cents", Check.isAmount draft.total)
      , ("items", not (null draft.items) && length draft.items <= maximumItems)
      ]
        <> zip (Check.placesOf "items") (map isItem draft.items)

-- | It is more than any purchase has.
maximumItems :: Int
maximumItems = 1_000

isItem :: Item -> Bool
isItem item =
  Check.isText Check.maximumDescription (Text.strip item.description)
    && Check.isOptionalText Check.maximumDescription item.code
    && Check.isOptionalText Check.maximumDescription item.unit
    && (item.quantity > Quantity 0 && item.quantity <= maximumQuantity)
    && (item.unitPrice >= Money.zero && item.unitPrice <= maximumUnitPrice)
    && (item.total >= Money.zero && item.total <= Money.maximumAmount)

-- | It is a million reais.
maximumUnitPrice :: Cents
maximumUnitPrice = Money.cents 100_000_000

-- | Which entries a coupon may belong to.
data Match = Match
  { recorded :: Maybe Transaction
  -- ^ the entry that already has the coupon
  , similar :: [Transaction]
  -- ^ the open expenses of the same amount, on a day close to the purchase, that have no
  -- coupon
  }

-- | How many days away from the purchase a bank may record it.
matchDays :: Int
matchDays = 3

-- | The fields of a coupon. What is absent stays empty, and 'check' reports it.
couponFields :: Fields Draft
couponFields =
  Draft
    <$> Fields.withDefault "access_key" ""
    <*> Fields.withDefault "store" ""
    <*> Fields.optional "date"
    <*> Fields.withDefault "total_cents" Money.zero
    <*> Fields.withDefault "items" []

-- | The coupon in JSON.
couponPairs :: Coupon -> [Pair]
couponPairs coupon =
  [ "access_key" .= coupon.key
  , "store" .= coupon.store
  , "date" .= coupon.date
  , "total_cents" .= coupon.total
  , "items" .= coupon.items
  ]

instance FromHttpApiData AccessKey where
  parseUrlPiece = maybe (Left "invalid access key") Right . parseKey

instance ToJSON Coupon where
  toJSON = object . couponPairs

instance FromJSON Draft where
  parseJSON = Fields.record "Coupon" couponFields

instance ToJSON Item where
  toJSON item =
    object
      [ "description" .= item.description
      , "code" .= item.code
      , "quantity_e4" .= item.quantity
      , "unit" .= item.unit
      , "unit_price_cents" .= item.unitPrice
      , "total_cents" .= item.total
      ]

instance FromJSON Item where
  parseJSON =
    Fields.record "Item" $
      Item
        <$> Fields.withDefault "description" ""
        <*> Fields.withDefault "code" ""
        <*> Fields.withDefault "quantity_e4" (Quantity 0)
        <*> Fields.withDefault "unit" ""
        <*> Fields.withDefault "unit_price_cents" Money.zero
        <*> Fields.withDefault "total_cents" Money.zero

instance ToJSON Match where
  toJSON match = object ["recorded" .= match.recorded, "similar" .= match.similar]
