-- | How much more a person pays for what they buy again and again, beside the official index.
module FinTrack.Ledger.Inflation
  ( -- * Official index
    Draft (..)
  , MonthlyChange (..)
  , Index
  , check

    -- * Personal inflation
  , Inflation (..)
  , Basket (..)
  , Official (..)
  , Change (..)
  , measure
  , neededProducts
  , neededDays
  )
where

import Data.Aeson (FromJSON (..), ToJSON (..), object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down (..))
import Data.Text (Text)
import FinTrack.Calendar (Month)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Coupon (Coupon)
import FinTrack.Ledger.Price (History (..), Price (..), changeBetween, histories, priceOf)
import FinTrack.Money (BasisPoints (..), Cents)
import FinTrack.Money qualified as Money
import FinTrack.Service.Fields (record, required, withDefault)

-- | The official index as it was sent, still to be checked.
newtype Draft = Draft {index :: [MonthlyChange]}

instance FromJSON Draft where
  parseJSON = record "inflation" (Draft <$> withDefault "index" [])

-- | How much prices changed in a month.
data MonthlyChange = MonthlyChange
  { month :: Month
  , change :: BasisPoints
  }
  deriving stock (Eq, Show)

instance FromJSON MonthlyChange where
  parseJSON = record "month" (MonthlyChange <$> required "month" <*> required "change_bp")

-- | The official change of each month.
newtype Index = Index (Map Month BasisPoints)
  deriving stock (Eq, Show)

-- | Accepts an index, even an empty one: the person still sees their own prices.
check :: Draft -> Either [Text] Index
check draft
  | length draft.index > maximumMonths || any (isWild . (.change)) draft.index = Left ["index"]
  | otherwise = Right (Index (Map.fromList [(one.month, one.change) | one <- draft.index]))
 where
  maximumMonths = 60
  isWild (BasisPoints change) = abs change > wildChange
  -- Prices that double in a month, or that cost nothing.
  wildChange = 10_000

-- | What happened to the prices of a person.
data Inflation = Inflation
  { count :: Int
  -- ^ how many products can be compared
  , basket :: Maybe Basket
  -- ^ nothing while the products are too few to mean anything
  , products :: [Change]
  -- ^ from the one that weighs the most on the basket to the one that helps the most
  }
  deriving stock (Eq, Show)

-- | The same purchase, at the first prices and at the latest ones.
data Basket = Basket
  { before :: Cents
  , now :: Cents
  , official :: Maybe Official
  -- ^ nothing when the index does not cover the comparison
  }
  deriving stock (Eq, Show)

-- | What the basket would cost now if its prices had followed the official index.
data Official = Official
  { amount :: Cents
  , until :: Month
  -- ^ the last month that the index counts
  }
  deriving stock (Eq, Show)

-- | A product at its first and at its latest price, in the quantity of the last time.
data Change = Change
  { description :: Text
  , unit :: Text
  , first :: Price
  , latest :: Price
  , before :: Cents
  , now :: Cents
  }
  deriving stock (Eq, Show)

-- | Fewer products than this would tell about them, and not about the life of a person.
neededProducts :: Int
neededProducts = 5

-- | Closer purchases tell the price of a store or of a day, and not a change over time.
neededDays :: Int
neededDays = 28

-- | Compares the prices of everything that was bought again after some time.
measure
  :: Index
  -- ^ the official change of each month
  -> [Coupon]
  -- ^ the purchases, in any order
  -> Inflation
measure index coupons
  | count < neededProducts = Inflation{count, basket = Nothing, products = []}
  | otherwise =
      Inflation
        { count
        , basket =
            Just
              Basket
                { before = foldMap (.before) changes
                , now = foldMap (.now) changes
                , official = officialCost index changes
                }
        , products = take maximumProducts (sortOn weight changes)
        }
 where
  count = length changes
  changes = [changeOf history | history <- histories coupons, isFarApart history]
  isFarApart history = Calendar.daysUntil history.latest.date history.first.date >= neededDays
  weight one = (Down (increase one), one.description, one.unit)
  -- Far more than a person reads. The basket counts all of them.
  maximumProducts = 100

changeOf :: History -> Change
changeOf history =
  Change
    { description = history.description
    , unit = history.unit
    , first = history.first
    , latest = history.latest
    , before = priceOf history.quantity history.first
    , now = priceOf history.quantity history.latest
    }

-- | How much more the product costs, in cents.
increase :: Change -> Cents
increase one = one.now <> Money.negate one.before

-- | Each product follows the index between its own two purchases. Only the total is rounded.
officialCost :: Index -> [Change] -> Maybe Official
officialCost (Index index) changes = do
  (firstMonth, _) <- Map.lookupMin index
  (lastMonth, _) <- Map.lookupMax index
  costs <- traverse (costAt lastMonth) changes
  pure
    Official
      { amount = Money.cents (Money.roundHalfAway (sum costs))
      , until = foldl' max firstMonth [min lastMonth (monthOf one.latest) | one <- changes]
      }
 where
  monthOf price = Calendar.monthOf price.date
  -- The index of the last months comes out later: until then, they count as no change.
  costAt lastMonth one = do
    factors <- traverse factorOf (monthsAfter (monthOf one.first) (min lastMonth (monthOf one.latest)))
    pure (toRational (Money.toInteger one.before) * product factors)
  factorOf month = do
    BasisPoints change <- Map.lookup month index
    pure (1 + toRational change / toRational wholePoints)
  BasisPoints wholePoints = Money.whole

-- | The index of a month is the change since the month before it, so the first one is out.
monthsAfter
  :: Month
  -- ^ the month of the first price
  -> Month
  -- ^ the month of the latest price
  -> [Month]
monthsAfter start end = Calendar.monthsFrom (Calendar.monthsUntil end start) (Calendar.addMonths 1 start)

instance ToJSON Inflation where
  toJSON inflation =
    object
      [ "count" .= inflation.count
      , "needed" .= neededProducts
      , "needed_days" .= neededDays
      , "basket" .= inflation.basket
      , "products" .= inflation.products
      ]

instance ToJSON Basket where
  toJSON basket =
    object
      [ "before_cents" .= basket.before
      , "now_cents" .= basket.now
      , "change_bp" .= changeBetween basket.before basket.now
      , "official" .= fmap official basket.official
      ]
   where
    official one =
      object
        [ "amount_cents" .= one.amount
        , "change_bp" .= changeBetween basket.before one.amount
        , "until" .= one.until
        ]

instance ToJSON Change where
  toJSON one =
    object
      [ "description" .= one.description
      , "unit" .= one.unit
      , "first" .= one.first
      , "latest" .= one.latest
      , "increase_cents" .= increase one
      , "change_bp" .= changeBetween one.first.amount one.latest.amount
      ]
