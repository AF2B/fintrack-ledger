package postgres

import (
	"context"
	"errors"
	"fmt"
	"strings"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgerrcode"
	"github.com/jackc/pgx/v5"
	"github.com/jackc/pgx/v5/pgconn"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const selectLinks = `
SELECT id, archive_id, recurring_id, recurring_month
FROM transactions
WHERE owner_id = $1
ORDER BY occurred_on, id`

const selectAll = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1
ORDER BY occurred_on, id`

// deleteOwner removes everything an owner has, in an order the links accept.
var deleteOwner = [...]string{
	forgetAllDeleted,
	`DELETE FROM receipts WHERE owner_id = $1`,
	`DELETE FROM coupons WHERE owner_id = $1`,
	`DELETE FROM transactions WHERE owner_id = $1`,
	`DELETE FROM archives WHERE owner_id = $1`,
	`DELETE FROM recurring_entries WHERE owner_id = $1`,
	`DELETE FROM categories WHERE owner_id = $1`,
	`DELETE FROM transfers WHERE owner_id = $1`,
	`DELETE FROM accounts WHERE owner_id = $1`,
}

// Columns of each table, in the order a restore writes them.
var (
	categoryRestore  = strings.Fields(`owner_id id label icon removed`)
	archiveRestore   = strings.Fields(`owner_id id name origin month registered_on`)
	recurringRestore = strings.Fields(`
		owner_id id last_month applied_months first_month
		description category direction amount_cents day note account_id`)
	transactionRestore = strings.Fields(`
		owner_id id archive_id recurring_id recurring_month plan_id installment_number installment_count
		description category direction amount_cents occurred_on note account_id`)
	accountRestore = strings.Fields(`owner_id id removed name initial_cents closing_day due_day`)
	receiptRestore = strings.Fields(`owner_id transaction_id content`)
	couponRestore  = strings.Fields(`owner_id transaction_id access_key store bought_on total_cents`)
	itemRestore    = strings.Fields(`
		owner_id transaction_id position description code quantity_e4 unit unit_price_cents total_cents`)
	transferRestore = strings.Fields(`owner_id id from_account_id to_account_id amount_cents occurred_on note`)
)

// errDryRun undoes a restore that was only a test.
var errDryRun = errors.New("dry run")

// Backup returns everything the owner has, as of a single instant.
func (s *Store) Backup(ctx context.Context, owner ledger.OwnerID) (*ledger.Backup, error) {
	backup := &ledger.Backup{}
	snapshot := pgx.TxOptions{IsoLevel: pgx.RepeatableRead, AccessMode: pgx.ReadOnly}
	err := pgx.BeginTxFunc(ctx, s.pool, snapshot, func(tx pgx.Tx) (err error) {
		if backup.Categories, err = collect(ctx, tx, selectCategories, owner, scanCategory); err != nil {
			return err
		}
		if backup.Recurring, err = collect(ctx, tx, selectRecurring, owner, scanRecurring); err != nil {
			return err
		}
		if backup.Accounts, err = collect(ctx, tx, selectAccounts, owner, scanAccount); err != nil {
			return err
		}
		if backup.Transfers, err = collect(ctx, tx, selectTransfers, owner, scanTransfer); err != nil {
			return err
		}
		if backup.Archives, err = collect(ctx, tx, selectArchives, owner, scanArchive); err != nil {
			return err
		}
		if backup.Transactions, err = backupTransactions(ctx, tx, owner); err != nil {
			return err
		}
		if backup.Receipts, err = collect(ctx, tx, selectReceipts, owner, scanReceipt); err != nil {
			return err
		}
		backup.Coupons, err = backupCoupons(ctx, tx, owner)
		return err
	})
	if err != nil {
		return nil, fmt.Errorf("read backup: %w", err)
	}
	return backup, nil
}

// Restore replaces everything the owner has.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the backup belongs to
//   - backup: content, already validated
//   - dryRun: checks that the restore works and changes nothing
//
// The error is a [ledger.FieldError] when the database refuses the content.
func (s *Store) Restore(
	ctx context.Context,
	owner ledger.OwnerID,
	backup *ledger.Backup,
	dryRun bool,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		for _, statement := range deleteOwner {
			if _, err := tx.Exec(ctx, statement, uuid.UUID(owner)); err != nil {
				return err
			}
		}
		if err := restoreAll(ctx, tx, owner, backup); err != nil {
			return err
		}
		if dryRun {
			return errDryRun
		}
		return nil
	})
	if err != nil && !errors.Is(err, errDryRun) {
		return fmt.Errorf("restore backup: %w", refused(err))
	}
	return nil
}

func restoreAll(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	backup *ledger.Backup,
) error {
	id := uuid.UUID(owner)
	err := restore(ctx, tx, "categories", categoryRestore, backup.Categories,
		func(item *ledger.Category) []any {
			custom, _ := item.ID.CustomID() // validated before
			return []any{id, custom, item.Label, item.Icon, item.Removed}
		})
	if err != nil {
		return err
	}
	err = restore(ctx, tx, "accounts", accountRestore, backup.Accounts,
		func(item *ledger.Account) []any {
			return accountArguments(&item.AccountInput, id, item.ID, item.Removed)
		})
	if err != nil {
		return err
	}
	err = restore(ctx, tx, "transfers", transferRestore, backup.Transfers,
		func(item *ledger.Transfer) []any {
			return transferArguments(&item.TransferInput, id, item.ID)
		})
	if err != nil {
		return err
	}
	err = restore(ctx, tx, "archives", archiveRestore, backup.Archives,
		func(item *ledger.Archive) []any {
			return []any{id, item.ID, item.Name, item.Origin.String(), firstDay(item.Month), item.RegisteredOn.Time()}
		})
	if err != nil {
		return err
	}
	err = restore(ctx, tx, "recurring_entries", recurringRestore, backup.Recurring,
		func(item *ledger.Recurring) []any {
			return recurringArguments(
				&item.RecurringInput, id, item.ID, firstDay(item.LastMonth), firstDays(item.Applied), firstDay(item.First))
		})
	if err != nil {
		return err
	}
	err = restore(ctx, tx, "receipts", receiptRestore, backup.Receipts,
		func(item *ledger.Receipt) []any {
			return []any{id, item.TransactionID, item.Content}
		})
	if err != nil {
		return err
	}
	if err := insertCoupons(ctx, tx, owner, backup.Coupons); err != nil {
		return err
	}
	err = restore(ctx, tx, "transactions", transactionRestore, backup.Transactions,
		func(item *ledger.BackupTransaction) []any {
			keys := []any{id, item.ID, item.ArchiveID, item.RecurringID, firstDay(item.RecurringMonth), nil, nil, nil}
			if plan := item.Installment; plan != nil {
				keys = append(keys[:len(keys)-3], plan.PlanID, plan.Number, plan.Count)
			}
			return entryArguments(&item.Entry, keys...)
		})
	if err != nil {
		return err
	}
	_, err = tx.Exec(ctx, completeApplied, id)
	return err
}

// restore copies items into a table.
func restore[T any](
	ctx context.Context,
	tx pgx.Tx,
	table string,
	columns []string,
	items []T,
	values func(item *T) []any,
) error {
	_, err := tx.CopyFrom(ctx, pgx.Identifier{table}, columns,
		pgx.CopyFromSlice(len(items), func(index int) ([]any, error) {
			return values(&items[index]), nil
		}))
	if err != nil {
		return fmt.Errorf("restore %s: %w", table, err)
	}
	return nil
}

func backupCoupons(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
) ([]ledger.EntryCoupon, error) {
	rows, err := tx.Query(ctx, selectAllCoupons, uuid.UUID(owner))
	if err != nil {
		return nil, err
	}
	return collectCoupons(rows)
}

func backupTransactions(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
) ([]ledger.BackupTransaction, error) {
	transactions, err := collect(ctx, tx, selectAll, owner, scanTransaction)
	if err != nil {
		return nil, err
	}
	links, err := collect(ctx, tx, selectLinks, owner, scanLinks)
	if err != nil {
		return nil, err
	}
	// Both queries see the same snapshot in the same order.
	for index := range links {
		links[index].Transaction = transactions[index]
	}
	return links, nil
}

func scanLinks(row pgx.CollectableRow) (ledger.BackupTransaction, error) {
	var (
		links ledger.BackupTransaction
		month *time.Time
	)
	err := row.Scan(&links.ID, &links.ArchiveID, &links.RecurringID, &month)
	links.RecurringMonth = optionalMonth(month)
	return links, err
}

func collect[T any](
	ctx context.Context,
	tx pgx.Tx,
	query string,
	owner ledger.OwnerID,
	scan pgx.RowToFunc[T],
) ([]T, error) {
	rows, err := tx.Query(ctx, query, uuid.UUID(owner))
	if err != nil {
		return nil, err
	}
	return pgx.CollectRows(rows, scan)
}

// firstDay is how a month is stored; nil stays nil.
func firstDay(month *calendar.Month) *time.Time {
	if month == nil {
		return nil
	}
	first := month.Day(1).Time()
	return &first
}

// firstDays is how a list of months is stored. It is never nil: the column takes no null.
func firstDays(months []calendar.Month) []time.Time {
	days := make([]time.Time, len(months))
	for index := range months {
		days[index] = months[index].Day(1).Time()
	}
	return days
}

// refused translates the violation of a rule of the database.
func refused(err error) error {
	if violation, isDatabase := errors.AsType[*pgconn.PgError](err); isDatabase &&
		pgerrcode.IsIntegrityConstraintViolation(violation.Code) {
		return &ledger.FieldError{Field: violation.TableName}
	}
	return err
}
