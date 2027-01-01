-- | How much what a person buys costs over time.
module FinTrack.Ledger.Price
  ( Prices (..)
  , Basket (..)
  , Product (..)
  , Price (..)
  , comparePrices
  , comparedMonths

    -- * History
  , History (..)
  , histories
  , priceOf
  , changeBetween
  )
where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import FinTrack.Calendar (Date)
import FinTrack.Ledger.Coupon
  ( Coupon (..)
  , Item (..)
  , Quantity (..)
  , maximumQuantity
  , quantityScale
  )
import FinTrack.Ledger.Words (nameOf)
import FinTrack.Money (BasisPoints (..), Cents)
import FinTrack.Money qualified as Money

-- | The prices of everything that a person buys.
data Prices = Prices
  { basket :: Basket
  , products :: [Product]
  -- ^ the most bought ones, from the most frequent to the least
  }
  deriving stock (Eq, Show)

-- | One purchase of everything that was bought on two days or more, in the quantities of the
-- last time.
data Basket = Basket
  { count :: Int
  , before :: Cents
  -- ^ what it cost when each product was first bought
  , now :: Cents
  }
  deriving stock (Eq, Show)

-- | Something that a person buys, whatever the store.
data Product = Product
  { description :: Text
  , unit :: Text
  , days :: Int
  -- ^ on how many days it was bought
  , first :: Price
  , latest :: Price
  , cheapest :: Price
  -- ^ the lowest among the latest prices of each store
  }
  deriving stock (Eq, Show)

-- | What a unit cost in a store.
data Price = Price
  { amount :: Cents
  , store :: Text
  , date :: Date
  }
  deriving stock (Eq, Show)

-- | How many months back prices are compared.
comparedMonths :: Int
comparedMonths = 12

-- | How many products the answer has. The basket counts all of them.
maximumProducts :: Int
maximumProducts = 300

-- | Follows the price of every product.
comparePrices
  :: [Coupon]
  -- ^ the purchases, in any order
  -> Prices
comparePrices coupons =
  Prices
    { basket = foldMap basketOf [followed | followed <- followedProducts, (fst followed).days > 1]
    , products =
        take maximumProducts $
          sortOn (\one -> (Down one.days, one.description, one.unit)) (map fst followedProducts)
    }
 where
  followedProducts = [(productOf history, history.quantity) | history <- histories coupons]
  basketOf (one, quantity) =
    Basket{count = 1, before = priceOf quantity one.first, now = priceOf quantity one.latest}

instance Semigroup Basket where
  left <> right =
    Basket
      { count = left.count + right.count
      , before = left.before <> right.before
      , now = left.now <> right.now
      }

instance Monoid Basket where
  mempty = Basket{count = 0, before = Money.zero, now = Money.zero}

-- | The price of a quantity. Half a cent rounds up.
priceOf
  :: Quantity
  -- ^ how much is bought
  -> Price
  -- ^ what a unit costs
  -> Cents
priceOf (Quantity quantity) price =
  Money.cents ((Money.toInteger price.amount * quantity + quantityScale `div` 2) `div` quantityScale)

-- | How much more the second amount is, in relation to the first.
changeBetween
  :: Cents
  -- ^ the amount before, which means 100%
  -> Cents
  -- ^ the amount now
  -> BasisPoints
changeBetween before now
  | before == Money.zero = BasisPoints 0
  | otherwise = BasisPoints (compared - whole)
 where
  BasisPoints compared = Money.share now before
  BasisPoints whole = Money.whole

-- | Every price of a product.
data History = History
  { description :: Text
  , unit :: Text
  , first :: Price
  , latest :: Price
  , byStore :: [Price]
  -- ^ the latest price of each store, from the newest to the oldest
  , days :: Int
  -- ^ on how many days it was bought
  , quantity :: Quantity
  -- ^ what was bought on the last day
  }

-- | The history of every product that was bought.
histories :: [Coupon] -> [History]
histories = Map.elems . historiesOf

-- | Groups the items by product. The code does not help, because each store has its own. What
-- came for free has no price.
historiesOf :: [Coupon] -> Map (Text, Text) History
historiesOf coupons =
  foldl'
    remember
    Map.empty
    [ (coupon, item)
    | coupon <- sortOn (\coupon -> (coupon.date, coupon.key)) coupons
    , item <- coupon.items
    , item.unitPrice /= Money.zero
    ]
 where
  remember known (coupon, item) =
    Map.insertWith
      (\_ history -> bought price item.quantity history)
      (nameOf item.description, nameOf item.unit)
      new
      known
   where
    price = Price{amount = item.unitPrice, store = coupon.store, date = coupon.date}
    new =
      History
        { description = item.description
        , unit = item.unit
        , first = price
        , latest = price
        , byStore = [price]
        , days = 1
        , quantity = item.quantity
        }

-- | Adds a purchase to the history of a product.
bought :: Price -> Quantity -> History -> History
bought price quantity history =
  History
    { description = history.description
    , unit = history.unit
    , first = history.first
    , latest = price
    , byStore = price : filter ((/= nameOf price.store) . nameOf . (.store)) history.byStore
    , days = if isSameDay then history.days else history.days + 1
    , quantity = if isSameDay then together history.quantity quantity else quantity
    }
 where
  isSameDay = history.latest.date == price.date
  together (Quantity one) (Quantity other) = min maximumQuantity (Quantity (one + other))

productOf :: History -> Product
productOf history =
  Product
    { description = history.description
    , unit = history.unit
    , days = history.days
    , first = history.first
    , latest = history.latest
    , cheapest = cheapestOf history
    }

-- | Among equal prices, the most recent one is the one to choose.
cheapestOf :: History -> Price
cheapestOf history = foldl' cheaper history.latest history.byStore
 where
  cheaper best other = if other.amount < best.amount then other else best

instance ToJSON Prices where
  toJSON prices = object ["basket" .= prices.basket, "products" .= prices.products]

instance ToJSON Basket where
  toJSON basket =
    object
      [ "count" .= basket.count
      , "before_cents" .= basket.before
      , "now_cents" .= basket.now
      , "change_bp" .= changeBetween basket.before basket.now
      ]

instance ToJSON Product where
  toJSON one =
    object
      [ "description" .= one.description
      , "unit" .= one.unit
      , "days" .= one.days
      , "first" .= one.first
      , "latest" .= one.latest
      , "cheapest" .= one.cheapest
      , "change_bp" .= changeBetween one.first.amount one.latest.amount
      ]

instance ToJSON Price where
  toJSON price = object ["amount_cents" .= price.amount, "store" .= price.store, "date" .= price.date]
