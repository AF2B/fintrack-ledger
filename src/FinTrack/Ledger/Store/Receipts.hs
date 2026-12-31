{-# LANGUAGE MultilineStrings #-}

-- | Keeps the files that prove the entries.
module FinTrack.Ledger.Store.Receipts
  ( receipt
  , save
  , delete

    -- * Backup
  , selectAll
  , insertAll
  )
where

import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as Bytes
import Data.UUID.Types (UUID)
import FinTrack.Ledger.Receipt (Receipt (..), maximumBytesOfOwner)
import FinTrack.Ledger.Refusal (Refusal (..))
import FinTrack.Ledger.Store.Change
import FinTrack.Service.Database (Database, Query)
import FinTrack.Service.Database qualified as Database
import FinTrack.Service.Http.Combinators (Owner)

-- | The file that proves an entry, when it has one.
receipt :: Database -> Owner -> UUID -> IO (Maybe ByteString)
receipt database owner transaction =
  Database.run database $
    Database.firstRow
      "SELECT content FROM receipts WHERE owner_id = $1 AND transaction_id = $2"
      (Database.value owner <> Database.value transaction)
      Database.column

-- | Records the file that proves an entry, in the place of any other.
save :: Database -> Owner -> Receipt -> IO (Either Refusal ())
save database owner new = change database owner $ do
  checkEditable owner [new.transaction]
  others <-
    Database.query $
      Database.theRow
        """
        SELECT coalesce(sum(octet_length(content)), 0)::bigint
        FROM receipts
        WHERE owner_id = $1 AND transaction_id <> $2
        """
        (Database.value owner <> Database.value new.transaction)
        Database.column
  when (others + Bytes.length new.content > maximumBytesOfOwner) (Database.refuse ReceiptsFull)
  void . Database.query $
    Database.execute
      """
      INSERT INTO receipts (owner_id, transaction_id, content)
      VALUES ($1, $2, $3)
      ON CONFLICT (owner_id, transaction_id) DO UPDATE SET content = excluded.content
      """
      (Database.value owner <> Database.value new.transaction <> Database.value new.content)

-- | Removes the file that proves an entry, if there is one.
delete :: Database -> Owner -> UUID -> IO (Either Refusal ())
delete database owner transaction = change database owner $ do
  checkEditable owner [transaction]
  void . Database.query $
    Database.execute
      "DELETE FROM receipts WHERE owner_id = $1 AND transaction_id = $2"
      (Database.value owner <> Database.value transaction)

-- | Every file, without the one of an entry that was just deleted.
selectAll :: Owner -> Query [Receipt]
selectAll owner =
  Database.rows
    """
    SELECT transaction_id, content
    FROM receipts
    WHERE owner_id = $1 AND transaction_id IN (SELECT id FROM transactions WHERE owner_id = $1)
    ORDER BY transaction_id
    """
    (Database.value owner)
    (Receipt <$> Database.column <*> Database.column)

-- | Records files as they are.
insertAll :: Owner -> [Receipt] -> Query ()
insertAll owner items =
  void $
    Database.execute
      "INSERT INTO receipts (owner_id, transaction_id, content) SELECT $1, * FROM unnest($2::uuid[], $3::bytea[])"
      ( Database.value owner
          <> Database.many (map (.transaction) items)
          <> Database.many (map (.content) items)
      )
