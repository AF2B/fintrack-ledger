package postgres

import (
	"context"
	"fmt"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	closedMonthExists = `SELECT EXISTS (SELECT 1 FROM archives WHERE owner_id = $1 AND month = ANY($2))`

	insertArchive = `
INSERT INTO archives (owner_id, name, origin, month, registered_on)
VALUES ($1, $2, $3, $4, $5)
RETURNING id`

	archiveMonth = `
UPDATE transactions
SET archive_id = $2
WHERE owner_id = $1 AND archive_id IS NULL AND occurred_on >= $3 AND occurred_on < $4`

	selectClosing = `SELECT id FROM archives WHERE owner_id = $1 AND month = $2`

	reopenTransactions = `UPDATE transactions SET archive_id = NULL WHERE owner_id = $1 AND archive_id = $2`

	deleteArchive = `DELETE FROM archives WHERE owner_id = $1 AND id = $2`

	selectOrigin = `SELECT origin FROM archives WHERE owner_id = $1 AND id = $2`

	deleteArchived = `DELETE FROM transactions WHERE owner_id = $1 AND archive_id = $2`

	deleteAllArchived = `DELETE FROM transactions WHERE owner_id = $1 AND archive_id IS NOT NULL`

	deleteAllArchives = `DELETE FROM archives WHERE owner_id = $1`

	selectArchives = `
SELECT id, name, origin, month, registered_on
FROM archives
WHERE owner_id = $1
ORDER BY name`

	selectArchivedTotals = `
SELECT archive_id, date_trunc('month', occurred_on::timestamp)::date, category, direction,
       sum(amount_cents)::bigint, count(*)
FROM transactions
WHERE owner_id = $1 AND archive_id IS NOT NULL
GROUP BY 1, 2, 3, 4`
)

// CloseMonth archives every entry of a month, which then never changes.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the month belongs to
//   - month: month to close
//   - today: day the closing is registered on
//
// The error is [ledger.ErrMonthClosed] when it is closed already,
// [ledger.ErrNothingToSave] when it is empty, and [ledger.ErrDuplicate] when an
// imported file already has the name of its archive.
func (s *Store) CloseMonth(
	ctx context.Context,
	owner ledger.OwnerID,
	month calendar.Month,
	today calendar.Date,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkOpen(ctx, tx, owner, month); err != nil {
			return err
		}
		first := month.Day(1).Time()
		var archiveID uuid.UUID
		err := tx.QueryRow(ctx, insertArchive, uuid.UUID(owner), ledger.ClosingName(month),
			ledger.Closing.String(), first, today.Time()).Scan(&archiveID)
		if err != nil {
			return duplicate(err)
		}
		archived, err := tx.Exec(ctx, archiveMonth,
			uuid.UUID(owner), archiveID, first, month.AddMonths(1).Day(1).Time())
		if err != nil {
			return err
		}
		if archived.RowsAffected() == 0 {
			return ledger.ErrNothingToSave
		}
		return nil
	})
	if err != nil {
		return fmt.Errorf("close month: %w", err)
	}
	return nil
}

// ReopenMonth makes the entries of a closed month editable again. The error is
// [ledger.ErrNotFound] when the month is not closed.
func (s *Store) ReopenMonth(
	ctx context.Context,
	owner ledger.OwnerID,
	month calendar.Month,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		var archiveID uuid.UUID
		err := tx.QueryRow(ctx, selectClosing, uuid.UUID(owner), month.Day(1).Time()).Scan(&archiveID)
		if err != nil {
			return notFound(err)
		}
		if _, err := tx.Exec(ctx, reopenTransactions, uuid.UUID(owner), archiveID); err != nil {
			return err
		}
		_, err = tx.Exec(ctx, deleteArchive, uuid.UUID(owner), archiveID)
		return err
	})
	if err != nil {
		return fmt.Errorf("reopen month: %w", err)
	}
	return nil
}

// DeleteImport removes an imported file with its entries. The error is
// [ledger.ErrMonthClosed] for a closed month, which can only be reopened.
func (s *Store) DeleteImport(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		var code string
		if err := tx.QueryRow(ctx, selectOrigin, uuid.UUID(owner), id).Scan(&code); err != nil {
			return notFound(err)
		}
		if code != ledger.Import.String() {
			return ledger.ErrMonthClosed
		}
		if _, err := tx.Exec(ctx, deleteArchived, uuid.UUID(owner), id); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteArchive, uuid.UUID(owner), id)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete import: %w", err)
	}
	return nil
}

// ClearHistory removes every archive with its entries.
func (s *Store) ClearHistory(ctx context.Context, owner ledger.OwnerID) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if _, err := tx.Exec(ctx, deleteAllArchived, uuid.UUID(owner)); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteAllArchives, uuid.UUID(owner))
		return err
	})
	if err != nil {
		return fmt.Errorf("clear history: %w", err)
	}
	return nil
}

// Archives returns the archives of the owner, sorted by name.
func (s *Store) Archives(ctx context.Context, owner ledger.OwnerID) ([]ledger.Archive, error) {
	rows, err := s.pool.Query(ctx, selectArchives, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query archives: %w", err)
	}
	archives, err := pgx.CollectRows(rows, scanArchive)
	if err != nil {
		return nil, fmt.Errorf("read archives: %w", err)
	}
	return archives, nil
}

// ArchivedTotals sums the archived entries of the owner.
func (s *Store) ArchivedTotals(ctx context.Context, owner ledger.OwnerID) ([]ledger.ArchivedTotal, error) {
	rows, err := s.pool.Query(ctx, selectArchivedTotals, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query archived totals: %w", err)
	}
	totals, err := pgx.CollectRows(rows, scanArchivedTotal)
	if err != nil {
		return nil, fmt.Errorf("read archived totals: %w", err)
	}
	return totals, nil
}

// checkOpen refuses to write in a closed month.
func checkOpen(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	months ...calendar.Month,
) error {
	days := make([]time.Time, len(months))
	for index, month := range months {
		days[index] = month.Day(1).Time()
	}
	var closed bool
	if err := tx.QueryRow(ctx, closedMonthExists, uuid.UUID(owner), days).Scan(&closed); err != nil {
		return fmt.Errorf("look for closed month: %w", err)
	}
	if closed {
		return ledger.ErrMonthClosed
	}
	return nil
}

func scanArchive(row pgx.CollectableRow) (ledger.Archive, error) {
	var (
		stored       ledger.Archive
		originCode   string
		month        *time.Time
		registeredOn time.Time
	)
	err := row.Scan(&stored.ID, &stored.Name, &originCode, &month, &registeredOn)
	if err != nil {
		return ledger.Archive{}, err
	}
	if stored.Origin, err = ledger.ParseOrigin(originCode); err != nil {
		return ledger.Archive{}, err
	}
	if month != nil {
		closed := calendar.MonthOf(*month)
		stored.Month = &closed
	}
	stored.RegisteredOn = calendar.DateOf(registeredOn)
	return stored, nil
}

func scanArchivedTotal(row pgx.CollectableRow) (ledger.ArchivedTotal, error) {
	var (
		stored                      ledger.ArchivedTotal
		month                       time.Time
		categoryCode, directionCode string
	)
	err := row.Scan(&stored.ArchiveID, &month, &categoryCode, &directionCode, &stored.Amount, &stored.Count)
	if err != nil {
		return ledger.ArchivedTotal{}, err
	}
	if stored.Category, err = category.Parse(categoryCode); err != nil {
		return ledger.ArchivedTotal{}, err
	}
	if stored.Direction, err = flow.Parse(directionCode); err != nil {
		return ledger.ArchivedTotal{}, err
	}
	stored.Month = calendar.MonthOf(month)
	return stored, nil
}
