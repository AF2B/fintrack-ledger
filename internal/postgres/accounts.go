package postgres

import (
	"context"
	"fmt"
	"slices"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	accountColumns = `id, name, initial_cents, removed, closing_day, due_day`

	selectAccounts = `
SELECT ` + accountColumns + `
FROM accounts
WHERE owner_id = $1
ORDER BY lower(name), id`

	// selectBalances ignores what is still to happen: a person compares it with
	// what the bank shows today.
	selectBalances = `
SELECT ` + accountColumns + `, (initial_cents
    + (SELECT coalesce(sum(CASE direction WHEN $3 THEN amount_cents ELSE -amount_cents END), 0)
       FROM transactions
       WHERE owner_id = $1 AND account_id = accounts.id AND occurred_on <= $2)
    + (SELECT coalesce(sum(CASE to_account_id WHEN accounts.id THEN amount_cents ELSE -amount_cents END), 0)
       FROM transfers
       WHERE owner_id = $1 AND accounts.id IN (from_account_id, to_account_id) AND occurred_on <= $2)
)::bigint
FROM accounts
WHERE owner_id = $1
ORDER BY lower(name), id`

	insertAccount = `
INSERT INTO accounts (owner_id, name, initial_cents, closing_day, due_day)
VALUES ($1, $2, $3, $4, $5)
RETURNING id`

	updateAccount = `
UPDATE accounts
SET name = $3, initial_cents = $4, closing_day = $5, due_day = $6
WHERE owner_id = $1 AND id = $2 AND NOT removed
RETURNING id`

	removeAccount = `
UPDATE accounts
SET removed = true
WHERE owner_id = $1 AND id = $2 AND NOT removed
RETURNING id`

	selectCard = `SELECT closing_day, due_day FROM accounts WHERE owner_id = $1 AND id = $2`

	selectAccountEntries = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND account_id = $2 AND occurred_on >= $3 AND occurred_on < $4
ORDER BY occurred_on, id`

	countAccounts = `SELECT count(*) FROM accounts WHERE owner_id = $1 AND id = ANY($2)`

	setAccount = `UPDATE transactions SET account_id = $3 WHERE owner_id = $1 AND id = ANY($2)`
)

// Accounts returns every account of the owner, removed ones included.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person the accounts belong to
//   - today: last day that the balances count
func (s *Store) Accounts(
	ctx context.Context,
	owner ledger.OwnerID,
	today calendar.Date,
) ([]ledger.AccountBalance, error) {
	rows, err := s.pool.Query(ctx, selectBalances, uuid.UUID(owner), today.Time(), flow.Income.String())
	if err != nil {
		return nil, fmt.Errorf("query accounts: %w", err)
	}
	accounts, err := pgx.CollectRows(rows, func(row pgx.CollectableRow) (ledger.AccountBalance, error) {
		var balance money.Cents
		account, err := scanAccountWith(row, &balance)
		return ledger.AccountBalance{Account: account, Balance: balance}, err
	})
	if err != nil {
		return nil, fmt.Errorf("read accounts: %w", err)
	}
	return accounts, nil
}

// CreateAccount records an account, already normalized. The error is
// [ledger.ErrDuplicate] when the name is in use.
func (s *Store) CreateAccount(
	ctx context.Context,
	owner ledger.OwnerID,
	input ledger.AccountInput,
) (ledger.Account, error) {
	created := ledger.Account{AccountInput: input}
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return tx.QueryRow(ctx, insertAccount, accountArguments(&input, uuid.UUID(owner))...).Scan(&created.ID)
	})
	if err != nil {
		return ledger.Account{}, fmt.Errorf("create account: %w", duplicate(err))
	}
	return created, nil
}

// UpdateAccount changes the name and the initial amount of an account.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the account belongs to
//   - id: account to change
//   - input: new content, already normalized
//
// The error is [ledger.ErrNotFound] when the account is not in use, and
// [ledger.ErrDuplicate] when the name is.
func (s *Store) UpdateAccount(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
	input ledger.AccountInput,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return notFound(tx.QueryRow(ctx, updateAccount, accountArguments(&input, uuid.UUID(owner), id)...).Scan(&id))
	})
	if err != nil {
		return fmt.Errorf("update account: %w", duplicate(err))
	}
	return nil
}

// RemoveAccount takes an account out of use and keeps its name for the entries
// that have it.
func (s *Store) RemoveAccount(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return notFound(tx.QueryRow(ctx, removeAccount, uuid.UUID(owner), id).Scan(&id))
	})
	if err != nil {
		return fmt.Errorf("remove account: %w", err)
	}
	return nil
}

// SetAccount moves entries to an account: all of them, or none.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the entries belong to
//   - ids: entries to change, each one once
//   - account: account that they go to, or [uuid.Nil] for none
//
// The error is [ledger.ErrNotFound] when an entry does not exist, and
// [ledger.ErrMonthClosed] when one is archived.
func (s *Store) SetAccount(
	ctx context.Context,
	owner ledger.OwnerID,
	ids []uuid.UUID,
	account uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkAccounts(ctx, tx, owner, account); err != nil {
			return err
		}
		if err := checkEditable(ctx, tx, owner, ids...); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, setAccount, uuid.UUID(owner), ids, optionalID(account))
		return err
	})
	if err != nil {
		return fmt.Errorf("set account: %w", err)
	}
	return nil
}

// Card returns the days of a credit card, or nil when the account is not one.
// The error is [ledger.ErrNotFound] when the owner has no such account.
func (s *Store) Card(
	ctx context.Context,
	owner ledger.OwnerID,
	account uuid.UUID,
) (*ledger.Card, error) {
	var closingDay, dueDay *int
	if err := s.pool.QueryRow(ctx, selectCard, uuid.UUID(owner), account).Scan(&closingDay, &dueDay); err != nil {
		return nil, fmt.Errorf("read card: %w", notFound(err))
	}
	if closingDay == nil || dueDay == nil {
		return nil, nil //nolint:nilnil // an account that is not a card is not a failure
	}
	return &ledger.Card{ClosingDay: *closingDay, DueDay: *dueDay}, nil
}

// AccountEntries returns the entries of an account, by day.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person the account belongs to
//   - account: account of the entries
//   - first: first month
//   - last: last month, included
func (s *Store) AccountEntries(
	ctx context.Context,
	owner ledger.OwnerID,
	account uuid.UUID,
	first calendar.Month,
	last calendar.Month,
) ([]ledger.Transaction, error) {
	rows, err := s.pool.Query(ctx, selectAccountEntries,
		uuid.UUID(owner), account, first.Day(1).Time(), last.AddMonths(1).Day(1).Time())
	if err != nil {
		return nil, fmt.Errorf("query entries of account: %w", err)
	}
	entries, err := pgx.CollectRows(rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read entries of account: %w", err)
	}
	return entries, nil
}

// checkAccounts refuses an account that the owner never had. [uuid.Nil] is no
// account, which is always accepted.
func checkAccounts(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	accounts ...uuid.UUID,
) error {
	wanted := make([]uuid.UUID, 0, len(accounts))
	for _, account := range accounts {
		if account != uuid.Nil && !slices.Contains(wanted, account) { // a few accounts: a map would cost more
			wanted = append(wanted, account)
		}
	}
	if len(wanted) == 0 {
		return nil
	}
	var found int
	if err := tx.QueryRow(ctx, countAccounts, uuid.UUID(owner), wanted).Scan(&found); err != nil {
		return fmt.Errorf("look for accounts: %w", err)
	}
	if found != len(wanted) {
		return &ledger.FieldError{Field: "account"}
	}
	return nil
}

func scanAccount(row pgx.CollectableRow) (ledger.Account, error) {
	return scanAccountWith(row)
}

// scanAccountWith reads the columns of an account and the ones after them.
func scanAccountWith(row pgx.CollectableRow, others ...any) (ledger.Account, error) {
	var (
		stored             ledger.Account
		closingDay, dueDay *int
	)
	columns := slices.Concat(
		[]any{&stored.ID, &stored.Name, &stored.Initial, &stored.Removed, &closingDay, &dueDay},
		others,
	)
	err := row.Scan(columns...)
	if closingDay != nil && dueDay != nil {
		stored.Card = &ledger.Card{ClosingDay: *closingDay, DueDay: *dueDay}
	}
	return stored, err
}

// accountArguments appends the columns of an account to the keys of a statement.
func accountArguments(input *ledger.AccountInput, keys ...any) []any {
	var closingDay, dueDay *int
	if input.Card != nil {
		closingDay, dueDay = &input.Card.ClosingDay, &input.Card.DueDay
	}
	return append(keys, input.Name, int64(input.Initial), closingDay, dueDay)
}

func scanTransfer(row pgx.CollectableRow) (ledger.Transfer, error) {
	var (
		stored     ledger.Transfer
		occurredOn time.Time
	)
	err := row.Scan(&stored.ID, &stored.From, &stored.To, &stored.Amount, &occurredOn, &stored.Note)
	stored.Date = calendar.DateOf(occurredOn)
	return stored, err
}

// optionalID is how the absence of a link is stored.
func optionalID(id uuid.UUID) *uuid.UUID {
	if id == uuid.Nil {
		return nil
	}
	return &id
}
