-- | The routes of what a person keeps with an entry: its receipt and its fiscal coupon.
module FinTrack.Ledger.Api.Attachments
  ( AttachmentRoutes
  , attachmentRoutes
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.ByteString.Lazy qualified as LazyBytes
import Data.Int (Int64)
import FinTrack.Calendar (Date)
import FinTrack.Calendar qualified as Calendar
import FinTrack.Ledger.Api.Common
import FinTrack.Ledger.Backup (EntryCoupon (..))
import FinTrack.Ledger.Coupon (AccessKey, Coupon, Match)
import FinTrack.Ledger.Coupon qualified as Coupon
import FinTrack.Ledger.Inflation (Inflation, measure)
import FinTrack.Ledger.Inflation qualified as Inflation
import FinTrack.Ledger.Price (Prices, comparePrices, comparedMonths)
import FinTrack.Ledger.Receipt (Receipt (..))
import FinTrack.Ledger.Receipt qualified as Receipt
import FinTrack.Ledger.Shopping (Shopping)
import FinTrack.Ledger.Shopping qualified as Shopping
import FinTrack.Ledger.Store.Coupons qualified as Coupons
import FinTrack.Ledger.Store.Receipts qualified as Receipts
import FinTrack.Money qualified as Money
import FinTrack.Service.Http.Action (Action)
import FinTrack.Service.Http.Combinators
import FinTrack.Service.Http.File (File (..), Purpose (..), SendFile)
import GHC.Generics (Generic)
import Servant.API
import Servant.Server.Generic (AsServerT)

-- | A parameter that the address must have.
type Needed = QueryParam' '[Required, Strict]

-- | Receipts, coupons and what the coupons tell about prices.
data AttachmentRoutes mode = AttachmentRoutes
  { receipt :: mode :- "transactions" :> Id :> "receipt" :> SendFile
  , saveReceipt :: mode :- "transactions" :> Id :> "receipt" :> FileBody 2 :> PutNoContent
  , deleteReceipt :: mode :- "transactions" :> Id :> "receipt" :> DeleteNoContent
  , coupon :: mode :- "transactions" :> Id :> "coupon" :> Get '[JSON] Coupon
  , saveCoupon :: mode :- "transactions" :> Id :> "coupon" :> JsonBody 1 Coupon.Draft :> PutNoContent
  , deleteCoupon :: mode :- "transactions" :> Id :> "coupon" :> DeleteNoContent
  , matches
      :: mode
        :- "transactions"
          :> "coupon-matches"
          :> Needed "key" AccessKey
          :> Needed "total_cents" Int64
          :> Needed "date" Date
          :> Get '[JSON] Match
  , prices :: mode :- "transactions" :> "prices" :> Get '[JSON] Prices
  , inflation
      :: mode :- "transactions" :> "inflation" :> JsonBody 1 Inflation.Draft :> Post '[JSON] Inflation
  , shopping
      :: mode :- "transactions" :> "shopping" :> JsonBody 1 Shopping.Draft :> Post '[JSON] Shopping
  }
  deriving stock (Generic)

-- | Answers the routes of receipts and coupons.
attachmentRoutes :: Dependencies -> Owner -> AttachmentRoutes (AsServerT Action)
attachmentRoutes dependencies owner =
  AttachmentRoutes
    { receipt = \entry -> do
        content <- found (Receipts.receipt database owner entry)
        format <- checked (Receipt.check content)
        pure
          File
            { name = "comprovante"
            , mediaType = Receipt.mediaType format
            , purpose = Show
            , content = LazyBytes.fromStrict content
            }
    , saveReceipt = \entry content -> do
        _ <- checked (Receipt.check content)
        done (Receipts.save database owner Receipt{transaction = entry, content})
    , deleteReceipt = done . Receipts.delete database owner
    , coupon = found . Coupons.coupon database owner
    , saveCoupon = \entry draft -> do
        coupon <- checked (Coupon.check draft)
        done (Coupons.save database owner EntryCoupon{transaction = entry, coupon})
    , deleteCoupon = done . Coupons.delete database owner
    , matches = \key total date ->
        liftIO (Coupons.match database owner key (Money.cents (fromIntegral total)) date)
    , prices = comparePrices <$> recentCoupons
    , inflation = \draft -> do
        index <- checked (Inflation.check draft)
        measure index <$> recentCoupons
    , shopping = \draft -> do
        list <- checked (Shopping.check draft)
        Shopping.plan list <$> recentCoupons
    }
 where
  recentCoupons = do
    today <- currentDay dependencies
    liftIO (Coupons.since database owner (Calendar.addMonthsToDate (-comparedMonths) today))
  database = dependencies.database
