-- | Synthetic values that many tests use.
module FinTrack.Ledger.Sample
  ( date
  , month
  , category
  , cents
  , key
  , spent
  , earned
  , recorded
  , recordedAs
  , onDays

    -- * Purchases
  , market
  , corner
  , couponOf
  , itemOf

    -- * Changing an entry
  , onDay
  , noted
  , costing
  , comingIn

    -- * Generating
  , genAmount
  , genText
  )
where

import Data.Char (isControl)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time.Calendar (addDays)
import Data.UUID.Types (UUID)
import Data.UUID.Types qualified as Uuid
import Data.Word (Word64)
import FinTrack.Calendar (Date, Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Category (Category)
import FinTrack.Category qualified as Category
import FinTrack.Direction (Direction (..))
import FinTrack.Ledger.Coupon
  ( AccessKey
  , Coupon (..)
  , Item (..)
  , Quantity (..)
  , parseKey
  , quantityScale
  )
import FinTrack.Ledger.Entry (Entry (..), Transaction (..))
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

date :: Text -> Date
date text = sample text (Calendar.parseDate text)

month :: Text -> Month
month text = sample text (Calendar.parseMonth text)

category :: Text -> Category
category text = sample text (Category.parse text)

sample :: Text -> Maybe a -> a
sample text = fromMaybe (error ("the test has an invalid value: " <> Text.unpack text))

cents :: Integer -> Cents
cents = Money.cents

-- | An identifier that a test can write.
key :: Word64 -> UUID
key = Uuid.fromWords64 1

spent, earned :: Text -> Text -> Integer -> Text -> Entry
spent = entryOf Expense
earned = entryOf Income

entryOf
  :: Direction
  -> Text
  -> Text
  -- ^ the code of the category
  -> Integer
  -> Text
  -- ^ the day
  -> Entry
entryOf direction description code amount day =
  Entry
    { description
    , category = category code
    , direction
    , amount = cents amount
    , date = date day
    , note = ""
    , account = Nothing
    }

-- | Two stores.
market, corner :: Text
market = "Mercado Azul"
corner = "Mercado Verde"

-- | A purchase, with a number of its own.
couponOf :: Int -> Text -> Text -> [Item] -> Coupon
couponOf number store day items = Coupon{key = couponKey number, store, date = date day, total = cents 1, items}

couponKey :: Int -> AccessKey
couponKey number = sample digits (parseKey digits)
 where
  digits = Text.justifyRight 44 '0' (Text.show number)

-- | Some units of a product, with the price of each one.
itemOf :: Text -> Integer -> Integer -> Item
itemOf description units price =
  Item
    { description
    , code = ""
    , quantity = Quantity (units * quantityScale)
    , unit = "UN"
    , unitPrice = cents price
    , total = cents price
    }

-- | The entry as the ledger keeps it.
recorded :: Entry -> Transaction
recorded = recordedAs (key 0)

recordedAs :: UUID -> Entry -> Transaction
recordedAs identifier entry =
  Transaction
    { identifier
    , entry
    , installment = Nothing
    , isArchived = False
    , hasReceipt = False
    , hasCoupon = False
    }

-- | The days from one on.
onDays :: Int -> Date -> [Date]
onDays count start =
  mapMaybe
    (\offset -> Calendar.dateOf (addDays offset (Calendar.toDay start)))
    [0 .. toInteger count - 1]

onDay :: Date -> Entry -> Entry
onDay day entry = entryWith entry.amount day entry.note entry

noted :: Text -> Entry -> Entry
noted note entry = entryWith entry.amount entry.date note entry

costing :: Cents -> Entry -> Entry
costing amount entry = entryWith amount entry.date entry.note entry

-- | The same entry as money that comes in.
comingIn :: Entry -> Entry
comingIn entry =
  Entry
    { description = entry.description
    , category = entry.category
    , direction = Income
    , amount = entry.amount
    , date = entry.date
    , note = entry.note
    , account = entry.account
    }

entryWith :: Cents -> Date -> Text -> Entry -> Entry
entryWith amount day note entry =
  Entry
    { description = entry.description
    , category = entry.category
    , direction = entry.direction
    , amount
    , date = day
    , note
    , account = entry.account
    }

genAmount :: Gen Integer
genAmount = Gen.integral (Range.exponential 1 (Money.toInteger Money.maximumAmount))

-- | What a person can type. No control character: a cell of a spreadsheet does not hold one.
genText :: Int -> Gen Text
genText longest =
  Gen.text
    (Range.linear 0 longest)
    (Gen.frequency [(4, letters), (1, Gen.filter (not . isControl) Gen.unicode)])
 where
  letters = Gen.element ("aeiouAEIOU áéíãç#-_.,;=0123456789" :: String)
