-- | Where a shopping list costs less, by what the person paid in each store.
module FinTrack.Ledger.Shopping
  ( -- * Lists
    Draft (..)
  , Wanted (..)
  , List
  , check

    -- * Plans
  , Shopping (..)
  , Plan (..)
  , Line (..)
  , plan
  , maximumStores
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.Foldable1 (minimumBy)
import Data.List (sortOn, tails)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe, maybeToList)
import Data.Ord (Down (..), comparing)
import Data.Text (Text)
import Data.Text qualified as Text
import FinTrack.Ledger.Check qualified as Check
import FinTrack.Ledger.Coupon (Coupon, Quantity (..), maximumQuantity)
import FinTrack.Ledger.Price (History (..), Price (..), histories, priceOf)
import FinTrack.Ledger.Words (nameOf)
import FinTrack.Money (Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (record, withDefault)

-- | A shopping list before any check.
data Draft = Draft
  { items :: [Wanted]
  , tripCost :: Cents
  }

-- | Something to buy.
data Wanted = Wanted
  { description :: Text
  , unit :: Text
  , quantity :: Quantity
  }
  deriving stock (Eq, Show)

instance FromJSON Draft where
  parseJSON =
    record "shopping list" $
      Draft <$> withDefault "items" [] <*> withDefault "trip_cost_cents" Money.zero

instance FromJSON Wanted where
  parseJSON =
    record "item" $
      Wanted
        <$> withDefault "description" ""
        <*> withDefault "unit" ""
        <*> withDefault "quantity_e4" (Quantity 0)

-- | A shopping list that was checked.
newtype List = List Draft

-- | Accepts a list.
check
  :: Draft
  -> Either [Text] List
  -- ^ the names of the invalid fields and items, such as @items[2]@, or the list
check draft = if null invalid then Right (List draft) else Left invalid
 where
  invalid =
    Check.failures $
      [ ("items", not (null draft.items) && length draft.items <= maximumItems)
      , ("trip_cost_cents", draft.tripCost >= Money.zero && draft.tripCost <= Money.maximumAmount)
      ]
        <> zip (Check.placesOf "items") (map isWanted draft.items)
  -- A large purchase of a family for the month.
  maximumItems = 100
  isWanted item =
    Check.isText Check.maximumDescription (Text.strip item.description)
      && Check.isOptionalText Check.maximumDescription item.unit
      && (item.quantity > Quantity 0 && item.quantity <= maximumQuantity)

-- | The answer for a list.
data Shopping = Shopping
  { plans :: [Plan]
  -- ^ the best one first: it may take one store or two. The other one, when there is one, is
  -- the best with a single store
  , unknown :: [Wanted]
  -- ^ what has no known price anywhere
  }
  deriving stock (Eq, Show)

-- | Where to buy each item.
data Plan = Plan
  { stores :: [Text]
  , lines :: [Line]
  , missing :: [Wanted]
  -- ^ what these stores were never seen selling, although another one was
  , goods :: Cents
  , trips :: Cents
  , total :: Cents
  }
  deriving stock (Eq, Show)

-- | An item in the store where it is bought.
data Line = Line
  { wanted :: Wanted
  , price :: Price
  -- ^ the latest one in that store
  , cost :: Cents
  }
  deriving stock (Eq, Show)

-- | The latest price of an item in each store, by the plain name of the store.
type Offer = (Wanted, Map Text Price)

-- | How many stores are combined two by two. The ones that have more items of the list are
-- chosen: more stores than this would make the answer slow, and nobody visits them.
maximumStores :: Int
maximumStores = 40

-- | Compares every store, and every two of them. Leaving fewer items out comes first, and
-- then the cost, which includes one trip for each store.
plan
  :: List
  -> [Coupon]
  -- ^ the purchases, in any order
  -> Shopping
plan (List list) coupons =
  Shopping
    { plans = case (bestOf singles, bestOf pairs) of
        (Just single, Just pair) | rank pair < rank single -> [pair, single]
        (single, _) -> maybeToList single
    , unknown = [wanted | (wanted, offers) <- everyOffer, Map.null offers]
    }
 where
  known = offersOf coupons
  everyOffer = [(wanted, Map.findWithDefault Map.empty (productKey wanted) known) | wanted <- list.items]
  offered = filter (not . Map.null . snd) everyOffer
  planFor = planAt list.tripCost offered
  candidates = take maximumStores (storesOf offered)
  singles = map (planFor . pure) candidates
  -- Two stores that are not both needed are one store with a useless trip.
  pairs =
    filter ((> 1) . length . (.stores)) $
      [planFor [one, other] | one : others <- tails candidates, other <- others]
  productKey wanted = (nameOf wanted.description, nameOf wanted.unit)

-- | The prices of every product in every store.
offersOf :: [Coupon] -> Map (Text, Text) (Map Text Price)
offersOf coupons =
  Map.fromList
    [ ((nameOf history.description, nameOf history.unit), byName history.byStore)
    | history <- histories coupons
    ]
 where
  byName prices = Map.fromList [(nameOf price.store, price) | price <- prices]

-- | The stores that sell something of the list, from the one that has the most items.
storesOf :: [Offer] -> [Text]
storesOf offers = map fst (sortOn (\(store, count) -> (Down count, store)) (Map.toList counts))
 where
  counts = Map.unionsWith (+) [Map.map (const (1 :: Int)) stores | (_, stores) <- offers]

-- | Buys each item where it costs less among some stores.
planAt
  :: Cents
  -- ^ what each trip costs
  -> [Offer]
  -> [Text]
  -- ^ the plain names of the stores
  -> Plan
planAt tripCost offers chosen =
  Plan
    { stores
    , lines = bought
    , missing = [wanted | (wanted, prices) <- offers, null (pricesIn prices)]
    , goods
    , trips
    , total = goods <> trips
    }
 where
  bought = mapMaybe lineOf offers
  lineOf (wanted, prices) = lineAt wanted . cheapest <$> nonEmpty (pricesIn prices)
  lineAt wanted price = Line{wanted, price, cost = priceOf wanted.quantity price}
  pricesIn prices = mapMaybe (`Map.lookup` prices) chosen
  -- Among equal prices, the most recent one is the one to trust.
  cheapest = minimumBy (comparing (\one -> (one.amount, Down one.date, one.store)))
  stores = Map.elems (Map.fromList [(nameOf line.price.store, line.price.store) | line <- bought])
  goods = foldMap (.cost) bought
  trips = foldMap (const tripCost) stores

bestOf :: [Plan] -> Maybe Plan
bestOf = fmap (minimumBy (comparing rank)) . nonEmpty

-- | What makes a plan better than another one, the smallest first.
rank :: Plan -> (Int, Cents, Int, [Text])
rank one = (length one.missing, one.total, length one.stores, one.stores)

instance ToJSON Wanted where
  toJSON item =
    object ["description" .= item.description, "unit" .= item.unit, "quantity_e4" .= item.quantity]

instance ToJSON Shopping where
  toJSON shopping = object ["plans" .= shopping.plans, "unknown" .= shopping.unknown]

instance ToJSON Plan where
  toJSON one =
    object
      [ "stores" .= one.stores
      , "lines" .= one.lines
      , "missing" .= one.missing
      , "goods_cents" .= one.goods
      , "trips_cents" .= one.trips
      , "total_cents" .= one.total
      ]

instance ToJSON Line where
  toJSON line =
    object
      [ "description" .= line.wanted.description
      , "unit" .= line.wanted.unit
      , "quantity_e4" .= line.wanted.quantity
      , "price" .= line.price
      , "cost_cents" .= line.cost
      ]
