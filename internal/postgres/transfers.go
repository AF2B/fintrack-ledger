package postgres

import (
	"context"
	"fmt"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	transferColumns = `id, from_account_id, to_account_id, amount_cents, occurred_on, note`

	selectTransfers = `
SELECT ` + transferColumns + `
FROM transfers
WHERE owner_id = $1
ORDER BY occurred_on, id`

	selectLatestTransfers = `
SELECT ` + transferColumns + `
FROM transfers
WHERE owner_id = $1
ORDER BY occurred_on DESC, id DESC
LIMIT $2`

	insertTransfer = `
INSERT INTO transfers (owner_id, request_id, from_account_id, to_account_id, amount_cents, occurred_on, note)
VALUES ($1, $2, $3, $4, $5, $6, $7)
ON CONFLICT (owner_id, request_id) WHERE request_id IS NOT NULL DO NOTHING`

	sameTransferExists = `
SELECT EXISTS (
    SELECT 1 FROM transfers
    WHERE owner_id = $1 AND request_id = $2 AND from_account_id = $3 AND to_account_id = $4
      AND amount_cents = $5 AND occurred_on = $6 AND note = $7
)`

	selectTransferDay = `SELECT occurred_on FROM transfers WHERE owner_id = $1 AND id = $2`

	updateTransfer = `
UPDATE transfers
SET from_account_id = $3, to_account_id = $4, amount_cents = $5, occurred_on = $6, note = $7
WHERE owner_id = $1 AND id = $2`

	deleteTransfer = `DELETE FROM transfers WHERE owner_id = $1 AND id = $2`
)

// LatestTransfers returns the transfers of the owner, the latest first.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person the transfers belong to
//   - limit: how many to return, at most
func (s *Store) LatestTransfers(
	ctx context.Context,
	owner ledger.OwnerID,
	limit int,
) ([]ledger.Transfer, error) {
	rows, err := s.pool.Query(ctx, selectLatestTransfers, uuid.UUID(owner), limit)
	if err != nil {
		return nil, fmt.Errorf("query transfers: %w", err)
	}
	transfers, err := pgx.CollectRows(rows, scanTransfer)
	if err != nil {
		return nil, fmt.Errorf("read transfers: %w", err)
	}
	return transfers, nil
}

// CreateTransfer records a transfer. A repeated request records nothing.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the accounts belong to
//   - requestID: names the request, or nil when the client cannot repeat it
//   - input: content, already normalized
//
// The error is [ledger.ErrAlreadySent] when the first request had another
// content, and [ledger.ErrMonthClosed] when the month is closed.
func (s *Store) CreateTransfer(
	ctx context.Context,
	owner ledger.OwnerID,
	requestID *uuid.UUID,
	input *ledger.TransferInput,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		values := transferArguments(input, uuid.UUID(owner), requestID)
		inserted, err := tx.Exec(ctx, insertTransfer, values...)
		if err != nil {
			return err
		}
		if inserted.RowsAffected() > 0 { // a refusal from here on undoes it
			if err := checkAccounts(ctx, tx, owner, input.From, input.To); err != nil {
				return err
			}
			return checkOpen(ctx, tx, owner, input.Date.Month())
		}
		var isSame bool
		if err := tx.QueryRow(ctx, sameTransferExists, values...).Scan(&isSame); err != nil {
			return err
		}
		if !isSame {
			return ledger.ErrAlreadySent
		}
		return nil
	})
	if err != nil {
		return fmt.Errorf("create transfer: %w", err)
	}
	return nil
}

// UpdateTransfer replaces the content of a transfer.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the transfer belongs to
//   - id: transfer to change
//   - input: new content, already normalized
//
// The error is [ledger.ErrNotFound] when the owner has no such transfer, and
// [ledger.ErrMonthClosed] when the month it leaves or the one it goes to is closed.
func (s *Store) UpdateTransfer(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
	input *ledger.TransferInput,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkMovable(ctx, tx, owner, id); err != nil {
			return err
		}
		if err := checkAccounts(ctx, tx, owner, input.From, input.To); err != nil {
			return err
		}
		if err := checkOpen(ctx, tx, owner, input.Date.Month()); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, updateTransfer, transferArguments(input, uuid.UUID(owner), id)...)
		return err
	})
	if err != nil {
		return fmt.Errorf("update transfer: %w", err)
	}
	return nil
}

// DeleteTransfer removes a transfer. The error is [ledger.ErrNotFound] when the
// owner has no such transfer, and [ledger.ErrMonthClosed] when its month is closed.
func (s *Store) DeleteTransfer(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkMovable(ctx, tx, owner, id); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteTransfer, uuid.UUID(owner), id)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete transfer: %w", err)
	}
	return nil
}

// checkMovable refuses a transfer that does not exist or is in a closed month.
func checkMovable(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	var day time.Time
	if err := tx.QueryRow(ctx, selectTransferDay, uuid.UUID(owner), id).Scan(&day); err != nil {
		return notFound(err)
	}
	return checkOpen(ctx, tx, owner, calendar.MonthOf(day))
}

// transferArguments appends the columns of a transfer to the keys of a statement.
func transferArguments(input *ledger.TransferInput, keys ...any) []any {
	return append(keys, input.From, input.To, int64(input.Amount), input.Date.Time(), input.Note)
}
