package postgres

import (
	"context"
	"fmt"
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
	recurringColumns = `id, description, category, direction, amount_cents, day, note, account_id, last_month,
    applied_months, first_month`

	selectRecurring = `
SELECT ` + recurringColumns + `
FROM recurring_entries
WHERE owner_id = $1
ORDER BY day, description, id`

	insertRecurring = `
INSERT INTO recurring_entries (owner_id, description, category, direction, amount_cents, day, note, account_id)
VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
RETURNING id`

	// recurringExists follows [ledger.MayBeSameAccount].
	recurringExists = `
SELECT EXISTS (
    SELECT 1 FROM recurring_entries
    WHERE owner_id = $1 AND description = $2 AND category = $3 AND direction = $4
      AND amount_cents = $5 AND day = $6 AND id <> $7
      AND (account_id IS NULL OR $8::uuid IS NULL OR account_id = $8)
)`

	updateRecurring = `
UPDATE recurring_entries
SET description = $3, category = $4, direction = $5, amount_cents = $6, day = $7, note = $8,
    account_id = $9
WHERE owner_id = $1 AND id = $2
RETURNING id`

	deleteRecurring = `DELETE FROM recurring_entries WHERE owner_id = $1 AND id = $2 RETURNING id`

	// applyRecurring also skips an entry that a person typed by hand. The entries
	// of an imported file do not count: they are not in the month. The accounts follow
	// [ledger.MayBeSameAccount].
	applyRecurring = `
INSERT INTO transactions (
    owner_id, recurring_id, recurring_month,
    description, category, direction, amount_cents, occurred_on, note, account_id
)
SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10
WHERE NOT EXISTS (
    SELECT 1 FROM transactions
    WHERE owner_id = $1 AND description = $4 AND category = $5 AND direction = $6
      AND amount_cents = $7 AND occurred_on = $8 AND archive_id IS NULL
      AND (account_id IS NULL OR $10::uuid IS NULL OR account_id = $10)
)
ON CONFLICT (owner_id, recurring_id, recurring_month) WHERE recurring_id IS NOT NULL DO NOTHING`

	// selectSource also tells whether the entry already belongs to a recurring one.
	// The ID of a deleted one stays in the entries that it created.
	selectSource = `
SELECT occurred_on, EXISTS (
    SELECT 1 FROM recurring_entries WHERE owner_id = $1 AND id = transactions.recurring_id
)
FROM transactions
WHERE owner_id = $1 AND id = $2`

	linkSource = `
UPDATE transactions SET recurring_id = $3, recurring_month = $4 WHERE owner_id = $1 AND id = $2`

	markRecurring = `
UPDATE recurring_entries
SET last_month = greatest(last_month, $3),
    applied_months = ARRAY(SELECT unnest(applied_months) UNION SELECT $3 ORDER BY 1)
WHERE owner_id = $1 AND id = $2`

	startRecurring = `UPDATE recurring_entries SET first_month = $3 WHERE owner_id = $1 AND id = $2`

	// completeApplied finds the months that an older backup does not tell.
	completeApplied = `
UPDATE recurring_entries AS recurring
SET applied_months = ARRAY(
    SELECT recurring.last_month
    UNION
    SELECT recurring_month FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id
    ORDER BY 1
)
WHERE owner_id = $1 AND last_month IS NOT NULL AND applied_months = '{}'`
)

// Recurring returns every recurring entry of the owner.
func (s *Store) Recurring(ctx context.Context, owner ledger.OwnerID) ([]ledger.Recurring, error) {
	rows, err := s.pool.Query(ctx, selectRecurring, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query recurring entries: %w", err)
	}
	recurring, err := pgx.CollectRows(rows, scanRecurring)
	if err != nil {
		return nil, fmt.Errorf("read recurring entries: %w", err)
	}
	return recurring, nil
}

// CreateRecurring records an entry, already normalized.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entry belongs to
//   - input: what repeats
//   - source: entry that a person decided to repeat, which stays as the one of its
//     month, or [uuid.Nil]
//
// The error is [ledger.ErrDuplicate] when an equal one exists or the source already
// repeats, [ledger.ErrNotFound] when the owner has no such source, and
// [ledger.ErrMonthClosed] when the source is archived.
func (s *Store) CreateRecurring(
	ctx context.Context,
	owner ledger.OwnerID,
	input *ledger.RecurringInput,
	source uuid.UUID,
) (ledger.Recurring, error) {
	created := ledger.Recurring{RecurringInput: *input, Applied: []calendar.Month{}}
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkCategory(ctx, tx, owner, input.Category); err != nil {
			return err
		}
		if err := checkAccounts(ctx, tx, owner, input.Account); err != nil {
			return err
		}
		if err := checkUnique(ctx, tx, owner, uuid.Nil, input); err != nil {
			return err
		}
		err := tx.QueryRow(ctx, insertRecurring, recurringArguments(input, uuid.UUID(owner))...).Scan(&created.ID)
		if err != nil || source == uuid.Nil {
			return err
		}
		month, err := repeatSource(ctx, tx, owner, source, created.ID)
		created.LastMonth, created.First = &month, &month
		created.Applied = []calendar.Month{month}
		return err
	})
	if err != nil {
		return ledger.Recurring{}, fmt.Errorf("create recurring entry: %w", err)
	}
	return created, nil
}

// repeatSource makes an entry the one that the recurring one has in its month, and
// returns that month.
func repeatSource(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	source uuid.UUID,
	recurring uuid.UUID,
) (calendar.Month, error) {
	// What is history changes nothing, not even in a month that is still open.
	if err := checkEditable(ctx, tx, owner, source); err != nil {
		return calendar.Month{}, err
	}
	var (
		date    time.Time
		repeats bool
	)
	if err := tx.QueryRow(ctx, selectSource, uuid.UUID(owner), source).Scan(&date, &repeats); err != nil {
		return calendar.Month{}, notFound(err)
	}
	if repeats {
		return calendar.Month{}, ledger.ErrDuplicate
	}
	month := calendar.MonthOf(date)
	first := month.Day(1).Time()
	if _, err := tx.Exec(ctx, linkSource, uuid.UUID(owner), source, recurring, first); err != nil {
		return calendar.Month{}, err
	}
	if _, err := tx.Exec(ctx, startRecurring, uuid.UUID(owner), recurring, first); err != nil {
		return calendar.Month{}, err
	}
	_, err := tx.Exec(ctx, markRecurring, uuid.UUID(owner), recurring, first)
	return month, err
}

// UpdateRecurring replaces the content of a recurring entry. What it already
// created stays as it is. The error is [ledger.ErrDuplicate] when another entry
// is equal to the new content.
func (s *Store) UpdateRecurring(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
	input *ledger.RecurringInput,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkCategory(ctx, tx, owner, input.Category); err != nil {
			return err
		}
		if err := checkAccounts(ctx, tx, owner, input.Account); err != nil {
			return err
		}
		err := notFound(tx.QueryRow(ctx, updateRecurring, recurringArguments(input, uuid.UUID(owner), id)...).Scan(&id))
		if err != nil {
			return err
		}
		return checkUnique(ctx, tx, owner, id, input)
	})
	if err != nil {
		return fmt.Errorf("update recurring entry: %w", err)
	}
	return nil
}

// DeleteRecurring removes a recurring entry. What it already created stays.
func (s *Store) DeleteRecurring(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return notFound(tx.QueryRow(ctx, deleteRecurring, uuid.UUID(owner), id).Scan(&id))
	})
	if err != nil {
		return fmt.Errorf("delete recurring entry: %w", err)
	}
	return nil
}

// ApplyRecurring creates the entries of a month. Applying twice creates nothing.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - month: month that receives the entries
//   - only: the one recurring entry to apply, or nil for all that already started
//
// It returns how many entries were created. The error is [ledger.ErrNotFound]
// when the one asked for does not exist.
func (s *Store) ApplyRecurring(
	ctx context.Context,
	owner ledger.OwnerID,
	month calendar.Month,
	only *uuid.UUID,
) (int, error) {
	var created int
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkOpen(ctx, tx, owner, month); err != nil {
			return err
		}
		rows, err := tx.Query(ctx, selectRecurring, uuid.UUID(owner))
		if err != nil {
			return err
		}
		recurring, err := pgx.CollectRows(rows, scanRecurring)
		if err != nil {
			return err
		}
		if recurring, err = choose(recurring, only, month); err != nil {
			return err
		}
		for index := range recurring {
			inserted, err := applyOne(ctx, tx, owner, &recurring[index], month)
			if err != nil {
				return err
			}
			created += inserted
		}
		return nil
	})
	if err != nil {
		return 0, fmt.Errorf("apply recurring entries: %w", err)
	}
	return created, nil
}

// choose keeps the one entry asked for, whatever the month, or all that already started.
func choose(
	recurring []ledger.Recurring,
	only *uuid.UUID,
	month calendar.Month,
) ([]ledger.Recurring, error) {
	if only == nil {
		return slices.DeleteFunc(recurring, func(item ledger.Recurring) bool { //nolint:gocritic // signature of slices
			return !item.HasStarted(month)
		}), nil
	}
	for index := range recurring {
		if recurring[index].ID == *only {
			return recurring[index : index+1], nil
		}
	}
	return nil, ledger.ErrNotFound
}

func applyOne(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	recurring *ledger.Recurring,
	month calendar.Month,
) (int, error) {
	first := month.Day(1).Time()
	inserted, err := tx.Exec(ctx, applyRecurring,
		entryArguments(recurring.In(month), uuid.UUID(owner), recurring.ID, first)...)
	if err != nil {
		return 0, err
	}
	_, err = tx.Exec(ctx, markRecurring, uuid.UUID(owner), recurring.ID, first)
	return int(inserted.RowsAffected()), err
}

// checkUnique refuses an entry equal to another one, which a month would only
// receive once. The entry itself does not count.
func checkUnique(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	id uuid.UUID,
	input *ledger.RecurringInput,
) error {
	var exists bool
	err := tx.QueryRow(ctx, recurringExists, uuid.UUID(owner), input.Description, input.Category.String(),
		input.Direction.String(), int64(input.Amount), input.Day, id, optionalID(input.Account)).Scan(&exists)
	if err != nil {
		return err
	}
	if exists {
		return ledger.ErrDuplicate
	}
	return nil
}

func recurringArguments(input *ledger.RecurringInput, keys ...any) []any {
	return append(
		keys,
		input.Description,
		input.Category.String(),
		input.Direction.String(),
		int64(input.Amount),
		input.Day,
		input.Note,
		optionalID(input.Account),
	)
}

func scanRecurring(row pgx.CollectableRow) (ledger.Recurring, error) {
	var (
		stored                      ledger.Recurring
		categoryCode, directionCode string
		lastMonth, firstMonth       *time.Time
		applied                     []time.Time
		accountID                   *uuid.UUID
	)
	err := row.Scan(
		&stored.ID, &stored.Description, &categoryCode, &directionCode,
		&stored.Amount, &stored.Day, &stored.Note, &accountID, &lastMonth,
		&applied, &firstMonth,
	)
	if err != nil {
		return ledger.Recurring{}, err
	}
	if stored.Category, err = category.Parse(categoryCode); err != nil {
		return ledger.Recurring{}, err
	}
	if stored.Direction, err = flow.Parse(directionCode); err != nil {
		return ledger.Recurring{}, err
	}
	if accountID != nil {
		stored.Account = *accountID
	}
	stored.LastMonth, stored.First = optionalMonth(lastMonth), optionalMonth(firstMonth)
	stored.Applied = make([]calendar.Month, len(applied))
	for index, first := range applied {
		stored.Applied[index] = calendar.MonthOf(first)
	}
	return stored, nil
}

// optionalMonth undoes [firstDay].
func optionalMonth(first *time.Time) *calendar.Month {
	if first == nil {
		return nil
	}
	month := calendar.MonthOf(*first)
	return &month
}
