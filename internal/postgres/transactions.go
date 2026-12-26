package postgres

import (
	"context"
	"fmt"
	"slices"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"
	"github.com/jackc/pgx/v5/pgtype"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	// transactionColumns needs the owner in $1. Looking for the receipts and
	// the coupons of that owner alone matters: with EXISTS, PostgreSQL reads those of every person.
	transactionColumns = `id, description, category, direction, amount_cents, occurred_on, note, account_id,
    plan_id, installment_number, installment_count, archive_id IS NOT NULL,
    id IN (SELECT transaction_id FROM receipts WHERE owner_id = $1),
    id IN (SELECT transaction_id FROM coupons WHERE owner_id = $1)`

	selectMonths = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND occurred_on >= $2 AND occurred_on < $3 AND ` + ofMonths + `
ORDER BY occurred_on, id`

	selectEveryMonth = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND ` + ofMonths + `
ORDER BY occurred_on DESC, id`

	// ofMonths leaves out the entries of imported files: they are history only.
	ofMonths = `(archive_id IS NULL OR archive_id IN (
    SELECT id FROM archives WHERE owner_id = $1 AND month IS NOT NULL
))`

	// selectMonthNames avoids the time zone that date_trunc gives to a plain date.
	selectMonthNames = `
SELECT DISTINCT date_trunc('month', occurred_on::timestamp)::date AS month
FROM transactions
WHERE owner_id = $1 AND ` + ofMonths + `
ORDER BY month DESC`

	selectBalance = `
SELECT (
    (SELECT coalesce(sum(CASE direction WHEN $3 THEN amount_cents ELSE -amount_cents END), 0)
     FROM transactions
     WHERE owner_id = $1 AND (occurred_on < $2 OR NOT ` + ofMonths + `))
    + (SELECT coalesce(sum(initial_cents), 0) FROM accounts WHERE owner_id = $1)
)::bigint`

	// selectLivingCost leaves out what a plan or a recurring entry already tells.
	selectLivingCost = `
SELECT date_trunc('month', occurred_on::timestamp)::date, sum(amount_cents)::bigint
FROM transactions
WHERE owner_id = $1 AND occurred_on >= $2 AND occurred_on < $3 AND direction = $4
  AND plan_id IS NULL AND recurring_id IS NULL AND ` + ofMonths + `
GROUP BY 1`

	insertTransaction = `
INSERT INTO transactions (
    owner_id, request_id, description, category, direction, amount_cents, occurred_on, note, account_id
)
VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9)
RETURNING id`

	selectRequested = `SELECT ` + transactionColumns + ` FROM transactions WHERE owner_id = $1 AND request_id = $2`

	updateTransaction = `
UPDATE transactions
SET description = $3, category = $4, direction = $5, amount_cents = $6, occurred_on = $7, note = $8,
    account_id = $9
WHERE owner_id = $1 AND id = $2
`

	selectPlaces = `
SELECT count(*), coalesce(bool_or(archive_id IS NOT NULL), false)
FROM transactions
WHERE owner_id = $1 AND id = ANY($2)`

	setCategory = `UPDATE transactions SET category = $3 WHERE owner_id = $1 AND id = ANY($2)`

	// movedColumns are all of an open entry: none may be lost on the way back.
	movedColumns = `owner_id, id, request_id, recurring_id, recurring_month,
    plan_id, installment_number, installment_count,
    description, category, direction, amount_cents, occurred_on, note, account_id`

	deleteEntries = `
WITH gone AS (DELETE FROM transactions WHERE owner_id = $1 AND id = ANY($2) RETURNING *)
INSERT INTO deleted_transactions (` + movedColumns + `)
SELECT ` + movedColumns + ` FROM gone`

	restoreEntries = `
WITH back AS (DELETE FROM deleted_transactions WHERE owner_id = $1 AND id = ANY($2) RETURNING *)
INSERT INTO transactions (` + movedColumns + `)
SELECT ` + movedColumns + ` FROM back`

	selectDeletedDays = `SELECT occurred_on FROM deleted_transactions WHERE owner_id = $1 AND id = ANY($2)`

	forgetDeleted = `
DELETE FROM deleted_transactions
WHERE owner_id = $1 AND deleted_at < now() - make_interval(secs => $2)`

	forgetAllDeleted = `DELETE FROM deleted_transactions WHERE owner_id = $1`

	deleteTransactions = `DELETE FROM transactions WHERE owner_id = $1 AND archive_id IS NULL`

	// resetRecurring keeps only the months that are archived.
	resetRecurring = `
UPDATE recurring_entries AS recurring
SET last_month = (
    SELECT max(recurring_month) FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id
), applied_months = ARRAY(
    SELECT recurring_month FROM transactions WHERE owner_id = $1 AND recurring_id = recurring.id ORDER BY 1
)
WHERE owner_id = $1 AND last_month IS NOT NULL`
)

// defaultMonthCapacity is how many entries most months fit in: two for each day. It
// does not grow with the range, which may come from the dates of a file.
const defaultMonthCapacity = 64

// restorePeriod is how long a deleted entry can be taken back.
const restorePeriod = 10 * time.Minute

// Month returns every entry of a month, sorted by day.
func (s *Store) Month(
	ctx context.Context,
	owner ledger.OwnerID,
	month calendar.Month,
) ([]ledger.Transaction, error) {
	return s.MonthRange(ctx, owner, month, month)
}

// MonthRange returns every entry of a sequence of months, sorted by day.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person the entries belong to
//   - first: first month
//   - last: last month, included
func (s *Store) MonthRange(
	ctx context.Context,
	owner ledger.OwnerID,
	first calendar.Month,
	last calendar.Month,
) ([]ledger.Transaction, error) {
	rows, err := s.pool.Query(ctx, selectMonths,
		uuid.UUID(owner), first.Day(1).Time(), last.AddMonths(1).Day(1).Time())
	if err != nil {
		return nil, fmt.Errorf("query months: %w", err)
	}
	transactions, err := pgx.AppendRows(make([]ledger.Transaction, 0, defaultMonthCapacity), rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read months: %w", err)
	}
	return transactions, nil
}

// Search visits every entry of every month, the newest first. The entries of imported
// files are history only, and are left out.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person the entries belong to
//   - visit: receives each entry, which is only valid during the call
func (s *Store) Search(
	ctx context.Context,
	owner ledger.OwnerID,
	visit func(*ledger.Transaction),
) error {
	rows, err := s.pool.Query(ctx, selectEveryMonth, uuid.UUID(owner))
	if err != nil {
		return fmt.Errorf("query entries: %w", err)
	}
	defer rows.Close()
	for rows.Next() {
		transaction, err := scanTransaction(rows)
		if err != nil {
			return fmt.Errorf("read entries: %w", err)
		}
		visit(&transaction)
	}
	if err := rows.Err(); err != nil {
		return fmt.Errorf("read entries: %w", err)
	}
	return nil
}

// BalanceBefore returns what the accounts started with, and what is left of everything
// recorded before a month and of every imported file. The accounts that were removed
// count too: their entries stay. An imported entry is in no month, whatever its day is: left
// out here, it would only count when the month turns.
func (s *Store) BalanceBefore(
	ctx context.Context,
	owner ledger.OwnerID,
	month calendar.Month,
) (money.Cents, error) {
	var balance money.Cents
	err := s.pool.QueryRow(ctx, selectBalance,
		uuid.UUID(owner), month.Day(1).Time(), flow.Income.String()).Scan(&balance)
	if err != nil {
		return 0, fmt.Errorf("read balance: %w", err)
	}
	return balance, nil
}

// LivingCost returns what each month spent besides installments and recurring entries.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person who spent it
//   - first: first month
//   - last: last month, included
func (s *Store) LivingCost(
	ctx context.Context,
	owner ledger.OwnerID,
	first calendar.Month,
	last calendar.Month,
) (map[calendar.Month]money.Cents, error) {
	rows, err := s.pool.Query(ctx, selectLivingCost,
		uuid.UUID(owner), first.Day(1).Time(), last.AddMonths(1).Day(1).Time(), flow.Expense.String())
	if err != nil {
		return nil, fmt.Errorf("query living cost: %w", err)
	}
	costs := make(map[calendar.Month]money.Cents, first.Until(last)+1)
	var (
		month  time.Time
		amount money.Cents
	)
	_, err = pgx.ForEachRow(rows, []any{&month, &amount}, func() error {
		costs[calendar.MonthOf(month)] = amount
		return nil
	})
	if err != nil {
		return nil, fmt.Errorf("read living cost: %w", err)
	}
	return costs, nil
}

// Months returns every month that has entries, the latest first.
func (s *Store) Months(ctx context.Context, owner ledger.OwnerID) ([]calendar.Month, error) {
	rows, err := s.pool.Query(ctx, selectMonthNames, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query names of months: %w", err)
	}
	months, err := pgx.CollectRows(rows, func(row pgx.CollectableRow) (calendar.Month, error) {
		var first time.Time
		err := row.Scan(&first)
		return calendar.MonthOf(first), err
	})
	if err != nil {
		return nil, fmt.Errorf("read names of months: %w", err)
	}
	return months, nil
}

// Create records an entry and returns it. A repeated request returns what the
// first one recorded.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entry belongs to
//   - requestID: names the request, or nil when the client cannot repeat it
//   - entry: content, already normalized
//
// The error is [ledger.ErrAlreadySent] when the first request had another
// content, and [ledger.ErrMonthClosed] when the month is closed.
func (s *Store) Create(
	ctx context.Context,
	owner ledger.OwnerID,
	requestID *uuid.UUID,
	entry *ledger.Entry,
) (ledger.Transaction, error) {
	created := ledger.Transaction{Entry: *entry}
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		recorded, err := recordedBefore(ctx, tx, selectRequested, owner, requestID, []ledger.Entry{*entry})
		if err != nil {
			return err
		}
		if len(recorded) > 0 {
			created = recorded[0]
			return nil
		}
		if err := checkLinks(ctx, tx, owner, entry); err != nil {
			return err
		}
		if err := checkOpen(ctx, tx, owner, entry.Date.Month()); err != nil {
			return err
		}
		return tx.QueryRow(ctx, insertTransaction, entryArguments(entry, uuid.UUID(owner), requestID)...).Scan(&created.ID)
	})
	if err != nil {
		return ledger.Transaction{}, fmt.Errorf("create transaction: %w", err)
	}
	return created, nil
}

// Update replaces the content of an entry.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entry belongs to
//   - id: entry to change
//   - entry: new content, already normalized
//
// The error is [ledger.ErrNotFound] when the owner has no such entry, and
// [ledger.ErrMonthClosed] when either month is closed.
func (s *Store) Update(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
	entry *ledger.Entry,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkLinks(ctx, tx, owner, entry); err != nil {
			return err
		}
		if err := checkEditable(ctx, tx, owner, id); err != nil {
			return err
		}
		if err := checkOpen(ctx, tx, owner, entry.Date.Month()); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, updateTransaction, entryArguments(entry, uuid.UUID(owner), id)...)
		return err
	})
	if err != nil {
		return fmt.Errorf("update transaction: %w", err)
	}
	return nil
}

// SetCategory moves entries to a category: all of them, or none.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - ids: entries to change, each one once
//   - id: category that they go to
//
// The error is [ledger.ErrNotFound] when an entry does not exist, and
// [ledger.ErrMonthClosed] when one is archived.
func (s *Store) SetCategory(
	ctx context.Context,
	owner ledger.OwnerID,
	ids []uuid.UUID,
	id category.ID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkCategory(ctx, tx, owner, id); err != nil {
			return err
		}
		if err := checkEditable(ctx, tx, owner, ids...); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, setCategory, uuid.UUID(owner), ids, id.String())
		return err
	})
	if err != nil {
		return fmt.Errorf("set category: %w", err)
	}
	return nil
}

// Delete removes entries, all of them or none. [Store.RestoreTransactions] takes
// them back while they are recent.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - ids: entries to delete, each one once
//
// The error is [ledger.ErrNotFound] when an entry does not exist, and
// [ledger.ErrMonthClosed] when one is archived.
func (s *Store) Delete(
	ctx context.Context,
	owner ledger.OwnerID,
	ids []uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkEditable(ctx, tx, owner, ids...); err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, forgetDeleted, uuid.UUID(owner), restorePeriod.Seconds()); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteEntries, uuid.UUID(owner), ids)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete transactions: %w", err)
	}
	return nil
}

// RestoreTransactions takes back entries that were deleted a moment ago, with
// their links to a plan or to a recurring entry: all of them, or none.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - ids: entries to take back, each one once
//
// The error is [ledger.ErrNotFound] when one is not among the deleted ones,
// [ledger.ErrMonthClosed] when its month was closed since then, and
// [ledger.ErrDuplicate] when another entry took its place.
func (s *Store) RestoreTransactions(
	ctx context.Context,
	owner ledger.OwnerID,
	ids []uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if _, err := tx.Exec(ctx, forgetDeleted, uuid.UUID(owner), restorePeriod.Seconds()); err != nil {
			return err
		}
		rows, err := tx.Query(ctx, selectDeletedDays, uuid.UUID(owner), ids)
		if err != nil {
			return err
		}
		days, err := pgx.CollectRows(rows, pgx.RowTo[time.Time])
		if err != nil {
			return err
		}
		if len(days) != len(ids) {
			return ledger.ErrNotFound
		}
		months := make([]calendar.Month, len(days))
		for index, day := range days {
			months[index] = calendar.MonthOf(day)
		}
		if err := checkOpen(ctx, tx, owner, months...); err != nil {
			return err
		}
		_, err = tx.Exec(ctx, restoreEntries, uuid.UUID(owner), ids)
		return duplicate(err)
	})
	if err != nil {
		return fmt.Errorf("restore transactions: %w", err)
	}
	return nil
}

// Clear removes every entry of the owner that is not archived. The recurring ones
// that were among them may be applied, and are expected, again.
func (s *Store) Clear(ctx context.Context, owner ledger.OwnerID) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if _, err := tx.Exec(ctx, forgetAllDeleted, uuid.UUID(owner)); err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, deleteTransactions, uuid.UUID(owner)); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, resetRecurring, uuid.UUID(owner))
		return err
	})
	if err != nil {
		return fmt.Errorf("clear transactions: %w", err)
	}
	return nil
}

// recordedBefore returns what an earlier request with the same ID recorded, or
// nothing when this is the first.
//
// Parameters:
//   - ctx: bounds the read
//   - tx: transaction that will record the request
//   - query: finds the entries of a request, in order
//   - owner: person the entries belong to
//   - requestID: names the request, or nil when it has no name
//   - wanted: what the request asks for
//
// The error is [ledger.ErrAlreadySent] when it recorded something else.
func recordedBefore(
	ctx context.Context,
	tx pgx.Tx,
	query string,
	owner ledger.OwnerID,
	requestID *uuid.UUID,
	wanted []ledger.Entry,
) ([]ledger.Transaction, error) {
	if requestID == nil {
		return nil, nil
	}
	rows, err := tx.Query(ctx, query, uuid.UUID(owner), *requestID)
	if err != nil {
		return nil, fmt.Errorf("query repeated request: %w", err)
	}
	recorded, err := pgx.CollectRows(rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read repeated request: %w", err)
	}
	return recorded, checkSame(recorded, wanted)
}

// checkSame refuses a repeated request that does not ask for what the first one
// recorded. Nothing recorded means that this is the first.
func checkSame(recorded []ledger.Transaction, wanted []ledger.Entry) error {
	isSame := slices.EqualFunc(recorded, wanted, func(stored ledger.Transaction, entry ledger.Entry) bool { //nolint:gocritic // signature of slices
		return stored.Entry == entry
	})
	if len(recorded) > 0 && !isSame {
		return ledger.ErrAlreadySent
	}
	return nil
}

// checkLinks refuses an entry whose category or account the owner never had.
func checkLinks(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	entry *ledger.Entry,
) error {
	if err := checkCategory(ctx, tx, owner, entry.Category); err != nil {
		return err
	}
	return checkAccounts(ctx, tx, owner, entry.Account)
}

// checkEditable refuses entries when one of them does not exist or is archived.
func checkEditable(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	ids ...uuid.UUID,
) error {
	var (
		found    int
		archived bool
	)
	if err := tx.QueryRow(ctx, selectPlaces, uuid.UUID(owner), ids).Scan(&found, &archived); err != nil {
		return err
	}
	switch {
	case archived:
		return ledger.ErrMonthClosed
	case found != len(ids):
		return ledger.ErrNotFound
	}
	return nil
}

// entryColumns names what [entryArguments] fills in, to copy many entries at once.
//
// Parameters:
//   - key: column of the second key, after the owner
func entryColumns(key string) []string {
	return []string{
		"owner_id", key, "description", "category", "direction", "amount_cents", "occurred_on", "note",
		"account_id",
	}
}

// entryArguments appends the columns of an entry to the keys of a statement.
func entryArguments(entry *ledger.Entry, keys ...any) []any {
	return append(
		keys,
		entry.Description,
		entry.Category.String(),
		entry.Direction.String(),
		int64(entry.Amount),
		entry.Date.Time(),
		entry.Note,
		optionalID(entry.Account),
	)
}

// scanTransaction runs for each entry of each month that a person opens. The
// identifiers are read as bytes: [uuid.UUID] would write each one as text and
// parse it again. The variables share one struct because pgx sends each of them
// to the heap.
func scanTransaction(row pgx.CollectableRow) (ledger.Transaction, error) {
	var read struct {
		stored                      ledger.Transaction
		categoryCode, directionCode string
		occurredOn                  time.Time
		accountID, planID           pgtype.UUID
		number, count               pgtype.Int4
	}
	stored := &read.stored
	err := row.Scan(
		(*[16]byte)(&stored.ID), &stored.Description, &read.categoryCode, &read.directionCode,
		(*int64)(&stored.Amount), &read.occurredOn, &stored.Note, &read.accountID, &read.planID, &read.number, &read.count,
		&stored.Archived, &stored.HasReceipt, &stored.HasCoupon,
	)
	if err != nil {
		return ledger.Transaction{}, err
	}
	if stored.Category, err = category.Parse(read.categoryCode); err != nil {
		return ledger.Transaction{}, err
	}
	if stored.Direction, err = flow.Parse(read.directionCode); err != nil {
		return ledger.Transaction{}, err
	}
	stored.Date = calendar.DateOf(read.occurredOn)
	stored.Account = read.accountID.Bytes // zero, as [uuid.Nil], when there is none
	if read.planID.Valid && read.number.Valid && read.count.Valid {
		stored.Installment = &ledger.Installment{
			PlanID: read.planID.Bytes, Number: int(read.number.Int32), Count: int(read.count.Int32),
		}
	}
	return *stored, nil
}
