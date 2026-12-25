package postgres

import (
	"context"
	"fmt"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	selectArchived = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND archive_id IS NOT NULL
ORDER BY occurred_on, id`

	selectImport = `SELECT id FROM archives WHERE owner_id = $1 AND name = $2 AND origin = $3`
)

// importedColumns are the columns of an entry that comes from a file.
var importedColumns = []string{
	"owner_id", "archive_id", "description", "category", "direction", "amount_cents", "occurred_on", "note",
}

// ArchivedTransactions returns every archived entry, sorted by day.
func (s *Store) ArchivedTransactions(ctx context.Context, owner ledger.OwnerID) ([]ledger.Transaction, error) {
	rows, err := s.pool.Query(ctx, selectArchived, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query archived transactions: %w", err)
	}
	transactions, err := pgx.CollectRows(rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read archived transactions: %w", err)
	}
	return transactions, nil
}

// ImportFiles archives every file, or none. A file replaces the import that has
// the same name.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the files belong to
//   - files: files whose entries are already normalized
//   - today: day the import is registered on
//
// The error is [ledger.ErrDuplicate] when a closed month has the same name.
func (s *Store) ImportFiles(
	ctx context.Context,
	owner ledger.OwnerID,
	files []ledger.ImportedFile,
	today calendar.Date,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		for _, file := range files {
			if err := importFile(ctx, tx, owner, file, today); err != nil {
				return fmt.Errorf("file with %d entries: %w", len(file.Entries), err)
			}
		}
		return nil
	})
	if err != nil {
		return fmt.Errorf("import files: %w", err)
	}
	return nil
}

func importFile(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	file ledger.ImportedFile,
	today calendar.Date,
) error {
	if err := dropImport(ctx, tx, owner, file.Name); err != nil {
		return err
	}
	var archiveID uuid.UUID
	err := tx.QueryRow(ctx, insertArchive,
		uuid.UUID(owner), file.Name, ledger.Import.String(), nil, today.Time()).Scan(&archiveID)
	if err != nil {
		return duplicate(err)
	}
	_, err = tx.CopyFrom(ctx, pgx.Identifier{"transactions"}, importedColumns,
		pgx.CopyFromSlice(len(file.Entries), func(index int) ([]any, error) {
			return entryArguments(&file.Entries[index], uuid.UUID(owner), archiveID), nil
		}))
	return err
}

// dropImport removes the import with a name, if there is one.
func dropImport(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	name string,
) error {
	rows, err := tx.Query(ctx, selectImport, uuid.UUID(owner), name, ledger.Import.String())
	if err != nil {
		return err
	}
	previous, err := pgx.CollectRows(rows, pgx.RowTo[uuid.UUID])
	if err != nil {
		return err
	}
	for _, id := range previous {
		if _, err := tx.Exec(ctx, deleteArchived, uuid.UUID(owner), id); err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, deleteArchive, uuid.UUID(owner), id); err != nil {
			return err
		}
	}
	return nil
}
