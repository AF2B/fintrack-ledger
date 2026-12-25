package postgres

import (
	"context"
	"errors"
	"fmt"

	"github.com/google/uuid"
	"github.com/jackc/pgerrcode"
	"github.com/jackc/pgx/v5"
	"github.com/jackc/pgx/v5/pgconn"

	"github.com/AF2B/fintrack-domain/category"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	selectCategories = `
SELECT id, label, icon, removed
FROM categories
WHERE owner_id = $1
ORDER BY lower(label), id`

	insertCategory = `
INSERT INTO categories (owner_id, label, icon)
VALUES ($1, $2, $3)
RETURNING id`

	removeCategory = `
UPDATE categories
SET removed = true
WHERE owner_id = $1 AND id = $2 AND NOT removed
RETURNING id`

	categoryExists = `SELECT EXISTS (SELECT 1 FROM categories WHERE owner_id = $1 AND id = $2)`
)

// Categories returns the custom categories of the owner, removed ones included.
func (s *Store) Categories(ctx context.Context, owner ledger.OwnerID) ([]ledger.Category, error) {
	rows, err := s.pool.Query(ctx, selectCategories, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query categories: %w", err)
	}
	categories, err := pgx.CollectRows(rows, scanCategory)
	if err != nil {
		return nil, fmt.Errorf("read categories: %w", err)
	}
	return categories, nil
}

// CreateCategory records a category, already normalized. The error is
// [ledger.ErrDuplicate] when the label is in use.
func (s *Store) CreateCategory(
	ctx context.Context,
	owner ledger.OwnerID,
	input ledger.CategoryInput,
) (ledger.Category, error) {
	var id uuid.UUID
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return tx.QueryRow(ctx, insertCategory, uuid.UUID(owner), input.Label, input.Icon).Scan(&id)
	})
	if err != nil {
		return ledger.Category{}, fmt.Errorf("create category: %w", duplicate(err))
	}
	return ledger.Category{ID: category.Custom(id), Label: input.Label, Icon: input.Icon}, nil
}

// RemoveCategory takes a category out of use and keeps its name for the entries
// that have it.
func (s *Store) RemoveCategory(
	ctx context.Context,
	owner ledger.OwnerID,
	id uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		return notFound(tx.QueryRow(ctx, removeCategory, uuid.UUID(owner), id).Scan(&id))
	})
	if err != nil {
		return fmt.Errorf("remove category: %w", err)
	}
	return nil
}

// checkCategory refuses a custom category that the owner never had.
func checkCategory(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	id category.ID,
) error {
	custom, isCustom := id.CustomID()
	if !isCustom {
		return nil
	}
	var exists bool
	if err := tx.QueryRow(ctx, categoryExists, uuid.UUID(owner), custom).Scan(&exists); err != nil {
		return fmt.Errorf("look for category: %w", err)
	}
	if !exists {
		return &ledger.FieldError{Field: "category"}
	}
	return nil
}

func scanCategory(row pgx.CollectableRow) (ledger.Category, error) {
	var (
		id     uuid.UUID
		stored ledger.Category
	)
	err := row.Scan(&id, &stored.Label, &stored.Icon, &stored.Removed)
	stored.ID = category.Custom(id)
	return stored, err
}

// duplicate translates the violation of a unique index.
func duplicate(err error) error {
	if violation, isDatabase := errors.AsType[*pgconn.PgError](err); isDatabase &&
		violation.Code == pgerrcode.UniqueViolation {
		return ledger.ErrDuplicate
	}
	return err
}
