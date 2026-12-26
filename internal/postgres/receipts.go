package postgres

import (
	"context"
	"fmt"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	selectReceipt = `SELECT transaction_id, content FROM receipts WHERE owner_id = $1 AND transaction_id = $2`

	// selectReceipts leaves out the file of an entry that was just deleted.
	selectReceipts = `
SELECT transaction_id, content
FROM receipts
WHERE owner_id = $1 AND transaction_id IN (SELECT id FROM transactions WHERE owner_id = $1)
ORDER BY transaction_id`

	// selectReceiptsSize leaves out the file that is about to be replaced.
	selectReceiptsSize = `
SELECT coalesce(sum(octet_length(content)), 0)
FROM receipts
WHERE owner_id = $1 AND transaction_id <> $2`

	saveReceipt = `
INSERT INTO receipts (owner_id, transaction_id, content)
VALUES ($1, $2, $3)
ON CONFLICT (owner_id, transaction_id) DO UPDATE SET content = excluded.content`

	deleteReceipt = `DELETE FROM receipts WHERE owner_id = $1 AND transaction_id = $2`

	dropLooseReceipts = `
DELETE FROM receipts
WHERE owner_id = $1
  AND NOT EXISTS (SELECT FROM transactions
      WHERE owner_id = receipts.owner_id AND id = receipts.transaction_id)
  AND NOT EXISTS (SELECT FROM deleted_transactions
      WHERE owner_id = receipts.owner_id AND id = receipts.transaction_id)`
)

// Receipt returns the file that proves an entry. The error is
// [ledger.ErrNotFound] when the owner has no such file.
func (s *Store) Receipt(
	ctx context.Context,
	owner ledger.OwnerID,
	transaction uuid.UUID,
) (*ledger.Receipt, error) {
	rows, err := s.pool.Query(ctx, selectReceipt, uuid.UUID(owner), transaction)
	if err != nil {
		return nil, fmt.Errorf("query receipt: %w", err)
	}
	receipt, err := pgx.CollectExactlyOneRow(rows, scanReceipt)
	if err != nil {
		return nil, fmt.Errorf("read receipt: %w", notFound(err))
	}
	return &receipt, nil
}

// SaveReceipt records the file that proves an entry, in place of any other.
//
// The error is [ledger.ErrNotFound] when the entry does not exist,
// [ledger.ErrMonthClosed] when it is archived, and [ledger.ErrReceiptsFull] when
// the owner has no room for the file.
func (s *Store) SaveReceipt(
	ctx context.Context,
	owner ledger.OwnerID,
	receipt *ledger.Receipt,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkEditable(ctx, tx, owner, receipt.TransactionID); err != nil {
			return err
		}
		var others int
		err := tx.QueryRow(ctx, selectReceiptsSize, uuid.UUID(owner), receipt.TransactionID).Scan(&others)
		if err != nil {
			return err
		}
		if others+len(receipt.Content) > ledger.MaxReceiptsBytes {
			return ledger.ErrReceiptsFull
		}
		_, err = tx.Exec(ctx, saveReceipt, uuid.UUID(owner), receipt.TransactionID, receipt.Content)
		return err
	})
	if err != nil {
		return fmt.Errorf("save receipt: %w", err)
	}
	return nil
}

// DeleteReceipt removes the file that proves an entry, if there is one. The
// errors about the entry are the ones of [Store.SaveReceipt].
func (s *Store) DeleteReceipt(
	ctx context.Context,
	owner ledger.OwnerID,
	transaction uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkEditable(ctx, tx, owner, transaction); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteReceipt, uuid.UUID(owner), transaction)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete receipt: %w", err)
	}
	return nil
}

func scanReceipt(row pgx.CollectableRow) (ledger.Receipt, error) {
	var receipt ledger.Receipt
	err := row.Scan(&receipt.TransactionID, &receipt.Content)
	return receipt, err
}
