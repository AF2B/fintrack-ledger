package postgres

import (
	"context"
	"encoding/binary"
	"fmt"
	"maps"
	"slices"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	selectBatch = `
SELECT ` + transactionColumns + `
FROM transactions
JOIN unnest($2::uuid[]) WITH ORDINALITY AS wanted (request, place) ON request_id = request
WHERE owner_id = $1
ORDER BY place`

	selectCategoryUses = `
SELECT description, direction, category, count(*), max(occurred_on)
FROM transactions
WHERE owner_id = $1 AND category <> $2
GROUP BY description, direction, category`
)

// CreateBatch records every entry, or none. A repeated request records nothing.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - requestID: names the request, or nil when the client cannot repeat it
//   - entries: contents, already normalized
//
// The error is [ledger.ErrAlreadySent] when the first request had other entries,
// and [ledger.ErrMonthClosed] when one of the months is closed.
func (s *Store) CreateBatch(
	ctx context.Context,
	owner ledger.OwnerID,
	requestID *uuid.UUID,
	entries []ledger.Entry,
) error {
	// The key after the last one tells whether the first request had more entries.
	keys := entryKeys(requestID, len(entries)+1)
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		recorded, err := batchBefore(ctx, tx, owner, keys)
		if err != nil {
			return err
		}
		if err := checkSame(recorded, entries); err != nil || len(recorded) > 0 {
			return err
		}
		if err := checkBatch(ctx, tx, owner, entries); err != nil {
			return err
		}
		_, err = tx.CopyFrom(ctx, pgx.Identifier{"transactions"}, entryColumns("request_id"),
			pgx.CopyFromSlice(len(entries), func(index int) ([]any, error) {
				return entryArguments(&entries[index], uuid.UUID(owner), keys[index]), nil
			}))
		return err
	})
	if err != nil {
		return fmt.Errorf("create batch of transactions: %w", err)
	}
	return nil
}

// entryKeys gives each entry of a request a key of its own, always the same, or
// nil when the request has no name.
func entryKeys(requestID *uuid.UUID, count int) []*uuid.UUID {
	keys := make([]*uuid.UUID, count)
	if requestID == nil {
		return keys
	}
	for index := range keys {
		var place [8]byte
		binary.BigEndian.PutUint64(place[:], uint64(index)) //nolint:gosec // an index is never negative
		key := uuid.NewSHA1(*requestID, place[:])
		keys[index] = &key
	}
	return keys
}

func batchBefore(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	keys []*uuid.UUID,
) ([]ledger.Transaction, error) {
	rows, err := tx.Query(ctx, selectBatch, uuid.UUID(owner), keys)
	if err != nil {
		return nil, fmt.Errorf("query repeated batch: %w", err)
	}
	recorded, err := pgx.CollectRows(rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read repeated batch: %w", err)
	}
	return recorded, nil
}

// checkBatch asks once about each category and each month: a batch repeats them.
func checkBatch(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	entries []ledger.Entry,
) error {
	categories := make(map[category.ID]struct{}, len(category.Builtins()))
	months := make(map[calendar.Month]struct{}, len(category.Builtins()))
	accounts := make([]uuid.UUID, len(entries))
	for index := range entries {
		accounts[index] = entries[index].Account
		categories[entries[index].Category] = struct{}{}
		months[entries[index].Date.Month()] = struct{}{}
	}
	for id := range categories {
		if err := checkCategory(ctx, tx, owner, id); err != nil {
			return err
		}
	}
	if err := checkAccounts(ctx, tx, owner, accounts...); err != nil {
		return err
	}
	return checkOpen(ctx, tx, owner, slices.Collect(maps.Keys(months))...)
}

// CategoryUses tells how often the owner gave each category to each description.
// An entry without a category of its own teaches nothing.
func (s *Store) CategoryUses(ctx context.Context, owner ledger.OwnerID) ([]ledger.CategoryUse, error) {
	rows, err := s.pool.Query(ctx, selectCategoryUses, uuid.UUID(owner), category.Other.String())
	if err != nil {
		return nil, fmt.Errorf("query uses of categories: %w", err)
	}
	uses, err := pgx.CollectRows(rows, scanCategoryUse)
	if err != nil {
		return nil, fmt.Errorf("read uses of categories: %w", err)
	}
	return uses, nil
}

func scanCategoryUse(row pgx.CollectableRow) (ledger.CategoryUse, error) {
	var (
		use                         ledger.CategoryUse
		directionCode, categoryCode string
		last                        time.Time
	)
	err := row.Scan(&use.Description, &directionCode, &categoryCode, &use.Count, &last)
	if err != nil {
		return ledger.CategoryUse{}, err
	}
	if use.Direction, err = flow.Parse(directionCode); err != nil {
		return ledger.CategoryUse{}, err
	}
	if use.Category, err = category.Parse(categoryCode); err != nil {
		return ledger.CategoryUse{}, err
	}
	use.Last = calendar.DateOf(last)
	return use, nil
}
