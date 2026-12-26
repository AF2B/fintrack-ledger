package postgres

import (
	"context"
	"errors"
	"fmt"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"
	"github.com/jackc/pgx/v5/pgxpool"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// lockOwner makes the writes of one owner run one at a time, until the end of
// the transaction. Rules that read before writing need no other lock.
const lockOwner = `SELECT pg_advisory_xact_lock(hashtextextended($1::text, 0))`

// Store keeps the data of the ledger; build it with [NewStore].
type Store struct {
	pool  *pgxpool.Pool
	turns *turns
}

// NewStore builds a store on an open pool.
func NewStore(pool *pgxpool.Pool) *Store {
	return &Store{pool: pool, turns: newTurns()}
}

// write runs an action in a transaction that is alone for its owner. Whatever
// removed an entry for good, its receipt and its coupon go along.
func (s *Store) write(
	ctx context.Context,
	owner ledger.OwnerID,
	action func(tx pgx.Tx) error,
) error {
	done, err := s.turns.wait(ctx, owner)
	if err != nil {
		return fmt.Errorf("wait for the turn: %w", err)
	}
	defer done()

	return pgx.BeginFunc(ctx, s.pool, func(tx pgx.Tx) error {
		if _, err := tx.Exec(ctx, lockOwner, uuid.UUID(owner)); err != nil {
			return fmt.Errorf("lock owner: %w", err)
		}
		if err := action(tx); err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, dropLooseReceipts, uuid.UUID(owner)); err != nil {
			return fmt.Errorf("drop loose receipts: %w", err)
		}
		if _, err := tx.Exec(ctx, dropLooseCoupons, uuid.UUID(owner)); err != nil {
			return fmt.Errorf("drop loose coupons: %w", err)
		}
		return nil
	})
}

// notFound translates the absence of a row.
func notFound(err error) error {
	if errors.Is(err, pgx.ErrNoRows) {
		return ledger.ErrNotFound
	}
	return err
}
