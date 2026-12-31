{-# LANGUAGE MultilineStrings #-}

-- | Keeps the fiscal coupons: what was bought with each entry.
module FinTrack.Ledger.Store.Coupons
  ( coupon
  , since
  , match
  , save
  , delete

    -- * Backup
  , selectAll
  , insertAll
  )
where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.UUID.Types (UUID)
import FinTrack.Calendar (Date)
import FinTrack.Direction (Direction (Expense))
import FinTrack.Ledger.Backup (EntryCoupon (..))
import FinTrack.Ledger.Coupon
  ( AccessKey
  , Coupon (..)
  , Item (..)
  , Match (..)
  , Quantity (..)
  , keyText
  , matchDays
  , parseKey
  )
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Ledger.Store.Line qualified as Line
import FinTrack.Money (Cents)
import FinTrack.Service.Database (Database, Parameters, Query, Row)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | What was bought with an entry, when it has a coupon.
coupon :: Database -> Owner -> UUID -> IO (Maybe Coupon)
coupon database owner transaction =
  fmap (.coupon) . listToMaybe
    <$> Database.run database (select owner "AND transaction_id = $2" (Database.value transaction))

-- | Every purchase from a day on.
since :: Database -> Owner -> Date -> IO [Coupon]
since database owner first =
  map (.coupon) <$> Database.run database (select owner "AND bought_on >= $2" (Database.value first))

-- | The entries that a purchase may already be.
match
  :: Database
  -> Owner
  -> AccessKey
  -> Cents
  -- ^ what was paid
  -> Date
  -- ^ the day of the purchase
  -> IO Match
match database owner key total date =
  Database.run database $ do
    recorded <-
      Line.select
        owner
        "AND id IN (SELECT transaction_id FROM coupons WHERE owner_id = $1 AND access_key = $2)"
        (Database.value (keyText key))
    similar <-
      Line.select
        owner
        """
        AND amount_cents = $2 AND direction = $3 AND archive_id IS NULL
          AND occurred_on BETWEEN $4::date - $5::integer AND $4::date + $5::integer
          AND id NOT IN (SELECT transaction_id FROM coupons WHERE owner_id = $1)
        ORDER BY abs(occurred_on - $4::date), id
        LIMIT $6
        """
        ( Database.value total
            <> Database.value Expense
            <> Database.value date
            <> Database.value matchDays
            <> Database.value maximumSimilar
        )
    pure Match{recorded = listToMaybe recorded, similar}

-- | More than a person can tell apart.
maximumSimilar :: Int
maximumSimilar = 5

-- | Records what was bought with an entry, in the place of any other coupon. Another entry
-- may already have it.
save :: Database -> Owner -> EntryCoupon -> IO (Either Refusal ())
save database owner new = change database owner $ do
  checkEditable owner [new.transaction]
  -- A coupon whose entry was just deleted is free again.
  _ <-
    Database.query $
      Database.execute
        """
        DELETE FROM coupons
        WHERE owner_id = $1 AND (transaction_id = $2 OR (access_key = $3
          AND transaction_id NOT IN (SELECT id FROM transactions WHERE owner_id = $1)))
        """
        (Database.value owner <> Database.value new.transaction <> Database.value (keyText new.coupon.key))
  insertAll owner [new] `Database.whenUnique` Duplicate

-- | Removes the coupon of an entry, if there is one.
delete :: Database -> Owner -> UUID -> IO (Either Refusal ())
delete database owner transaction = change database owner $ do
  checkEditable owner [transaction]
  void . Database.query $
    Database.execute
      "DELETE FROM coupons WHERE owner_id = $1 AND transaction_id = $2"
      (Database.value owner <> Database.value transaction)

-- | Every coupon.
selectAll :: Owner -> Query [EntryCoupon]
selectAll owner = select owner "" mempty

-- | Reads coupons, without the one of an entry that was just deleted.
select
  :: Owner
  -- ^ becomes @$1@
  -> Text
  -- ^ another condition, which starts with @AND@
  -> Parameters
  -- ^ the values from @$2@ on
  -> Query [EntryCoupon]
select owner condition parameters =
  map together . NonEmpty.groupBy isSame
    <$> Database.rows
      -- One line for each item, the ones of a coupon together.
      ( """
        SELECT transaction_id, access_key, store, bought_on, coupons.total_cents,
          description, code, quantity_e4, unit, unit_price_cents, coupon_items.total_cents
        FROM coupons
        JOIN coupon_items USING (owner_id, transaction_id)
        WHERE owner_id = $1 AND transaction_id IN (SELECT id FROM transactions WHERE owner_id = $1)\x20
        """
          <> condition
          <> " ORDER BY transaction_id, position"
      )
      (Database.value owner <> parameters)
      itemRow
 where
  isSame (one, _) (other, _) = one.transaction == other.transaction
  together ((one, item) :| others) =
    EntryCoupon{transaction = one.transaction, coupon = one.withItems (item : map snd others)}

-- | A coupon that still waits for its items.
data Head = Head
  { transaction :: UUID
  , withItems :: [Item] -> Coupon
  }

itemRow :: Row (Head, Item)
itemRow = (,) <$> (Head <$> Database.column <*> couponRow) <*> productRow
 where
  couponRow =
    Coupon
      <$> Database.parsedColumn "an invalid access key" parseKey
      <*> Database.column
      <*> Database.column
      <*> Database.column
  productRow =
    Item
      <$> Database.column
      <*> Database.column
      <*> (Quantity . toInteger @Int <$> Database.column)
      <*> Database.column
      <*> Database.column
      <*> Database.column

-- | Records coupons as they are.
insertAll :: Owner -> [EntryCoupon] -> Query ()
insertAll owner items = do
  _ <-
    Database.execute
      """
      INSERT INTO coupons (owner_id, transaction_id, access_key, store, bought_on, total_cents)
      SELECT $1, * FROM unnest($2::uuid[], $3::text[], $4::text[], $5::date[], $6::bigint[])
      """
      ( Database.value owner
          <> Database.many (map (.transaction) items)
          <> Database.many (map (keyText . (.coupon.key)) items)
          <> Database.many (map (.coupon.store) items)
          <> Database.many (map (.coupon.date) items)
          <> Database.many (map (.coupon.total) items)
      )
  void $
    Database.execute
      """
      INSERT INTO coupon_items (
        owner_id, transaction_id, position, description, code, quantity_e4, unit, unit_price_cents, total_cents
      )
      SELECT $1, * FROM unnest(
        $2::uuid[], $3::bigint[], $4::text[], $5::text[], $6::bigint[], $7::text[], $8::bigint[], $9::bigint[]
      )
      """
      ( Database.value owner
          <> Database.many [transaction | (transaction, _, _) <- places]
          <> Database.many [position | (_, position, _) <- places]
          <> Database.many [item.description | (_, _, item) <- places]
          <> Database.many [item.code | (_, _, item) <- places]
          <> Database.many [quantityOf item | (_, _, item) <- places]
          <> Database.many [item.unit | (_, _, item) <- places]
          <> Database.many [item.unitPrice | (_, _, item) <- places]
          <> Database.many [item.total | (_, _, item) <- places]
      )
 where
  places =
    [ (one.transaction, position, item)
    | one <- items
    , (position, item) <- zip [0 :: Int ..] one.coupon.items
    ]
  -- 'Coupon.check' keeps it far below the limit.
  quantityOf :: Item -> Int
  quantityOf item = let Quantity amount = item.quantity in fromInteger amount
