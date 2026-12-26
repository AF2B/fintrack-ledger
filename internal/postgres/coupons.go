package postgres

import (
	"context"
	"errors"
	"fmt"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	// matchDays is how far from the purchase a bank may record it.
	matchDays = 3
	// maxMatches is more than a person can tell apart.
	maxMatches = 5
	// expectedItems fits most purchases without growing.
	expectedItems = 32

	// selectCoupons gives one row to each item, the items of a coupon together.
	selectCoupons = `
SELECT transaction_id, access_key, store, bought_on, coupons.total_cents,
    description, code, quantity_e4, unit, unit_price_cents, coupon_items.total_cents
FROM coupons
JOIN coupon_items USING (owner_id, transaction_id)
WHERE owner_id = $1`

	orderCoupons = ` ORDER BY transaction_id, position`

	selectCoupon = selectCoupons + ofEntries + ` AND transaction_id = $2` + orderCoupons

	// ofEntries leaves out the coupon of an entry that was just deleted.
	ofEntries = ` AND transaction_id IN (SELECT id FROM transactions WHERE owner_id = $1)`

	selectAllCoupons = selectCoupons + ofEntries + orderCoupons

	selectBought = selectCoupons + ofEntries + ` AND bought_on >= $2` + orderCoupons

	selectCouponOwner = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1
  AND id IN (SELECT transaction_id FROM coupons WHERE owner_id = $1 AND access_key = $2)`

	selectSimilar = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND amount_cents = $2 AND direction = $3 AND archive_id IS NULL
  AND occurred_on BETWEEN $4::date - $5::integer AND $4::date + $5::integer
  AND id NOT IN (SELECT transaction_id FROM coupons WHERE owner_id = $1)
ORDER BY abs(occurred_on - $4::date), id
LIMIT $6`

	// replaceCoupons also frees a coupon whose entry was just deleted.
	replaceCoupons = `
DELETE FROM coupons
WHERE owner_id = $1 AND (transaction_id = $2 OR (access_key = $3
  AND transaction_id NOT IN (SELECT id FROM transactions WHERE owner_id = $1)))`

	deleteCoupon = `DELETE FROM coupons WHERE owner_id = $1 AND transaction_id = $2`

	dropLooseCoupons = `
DELETE FROM coupons
WHERE owner_id = $1
  AND NOT EXISTS (SELECT FROM transactions
      WHERE owner_id = coupons.owner_id AND id = coupons.transaction_id)
  AND NOT EXISTS (SELECT FROM deleted_transactions
      WHERE owner_id = coupons.owner_id AND id = coupons.transaction_id)`
)

// Coupon returns what was bought with an entry. The error is [ledger.ErrNotFound] when
// the owner has no such coupon.
func (s *Store) Coupon(
	ctx context.Context,
	owner ledger.OwnerID,
	transaction uuid.UUID,
) (*ledger.Coupon, error) {
	rows, err := s.pool.Query(ctx, selectCoupon, uuid.UUID(owner), transaction)
	if err != nil {
		return nil, fmt.Errorf("query coupon: %w", err)
	}
	coupons, err := collectCoupons(rows)
	if err != nil {
		return nil, fmt.Errorf("read coupon: %w", err)
	}
	if len(coupons) == 0 {
		return nil, ledger.ErrNotFound
	}
	return &coupons[0].Coupon, nil
}

// CouponsSince returns every purchase from a day on.
func (s *Store) CouponsSince(
	ctx context.Context,
	owner ledger.OwnerID,
	first calendar.Date,
) ([]ledger.Coupon, error) {
	rows, err := s.pool.Query(ctx, selectBought, uuid.UUID(owner), first.Time())
	if err != nil {
		return nil, fmt.Errorf("query coupons: %w", err)
	}
	found, err := collectCoupons(rows)
	if err != nil {
		return nil, fmt.Errorf("read coupons: %w", err)
	}
	coupons := make([]ledger.Coupon, len(found))
	for index := range found {
		coupons[index] = found[index].Coupon
	}
	return coupons, nil
}

// MatchCoupon finds the entries that a purchase may already be.
//
// Parameters:
//   - ctx: bounds the read
//   - owner: person who bought it
//   - key: access key of the coupon
//   - total: what was paid
//   - date: day of the purchase
func (s *Store) MatchCoupon(
	ctx context.Context,
	owner ledger.OwnerID,
	key string,
	total money.Cents,
	date calendar.Date,
) (*ledger.CouponMatch, error) {
	rows, err := s.pool.Query(ctx, selectCouponOwner, uuid.UUID(owner), key)
	if err != nil {
		return nil, fmt.Errorf("query entry of the coupon: %w", err)
	}
	match := &ledger.CouponMatch{}
	recorded, err := pgx.CollectExactlyOneRow(rows, scanTransaction)
	switch {
	case err == nil:
		match.Recorded = &recorded
	case !errors.Is(err, pgx.ErrNoRows):
		return nil, fmt.Errorf("read entry of the coupon: %w", err)
	}
	rows, err = s.pool.Query(ctx, selectSimilar,
		uuid.UUID(owner), int64(total), flow.Expense.String(), date.Time(), matchDays, maxMatches)
	if err != nil {
		return nil, fmt.Errorf("query similar entries: %w", err)
	}
	if match.Similar, err = pgx.CollectRows(rows, scanTransaction); err != nil {
		return nil, fmt.Errorf("read similar entries: %w", err)
	}
	return match, nil
}

// SaveCoupon records what was bought with an entry, in place of any other coupon.
//
// The error is [ledger.ErrNotFound] when the entry does not exist,
// [ledger.ErrMonthClosed] when it is archived, and [ledger.ErrDuplicate] when another
// entry already has the coupon.
func (s *Store) SaveCoupon(
	ctx context.Context,
	owner ledger.OwnerID,
	coupon *ledger.EntryCoupon,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkEditable(ctx, tx, owner, coupon.TransactionID); err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, replaceCoupons, uuid.UUID(owner), coupon.TransactionID, coupon.Key); err != nil {
			return err
		}
		return duplicate(insertCoupons(ctx, tx, owner, []ledger.EntryCoupon{*coupon}))
	})
	if err != nil {
		return fmt.Errorf("save coupon: %w", err)
	}
	return nil
}

// DeleteCoupon removes the coupon of an entry, if there is one. The errors about the
// entry are the ones of [Store.SaveCoupon].
func (s *Store) DeleteCoupon(
	ctx context.Context,
	owner ledger.OwnerID,
	transaction uuid.UUID,
) error {
	err := s.write(ctx, owner, func(tx pgx.Tx) error {
		if err := checkEditable(ctx, tx, owner, transaction); err != nil {
			return err
		}
		_, err := tx.Exec(ctx, deleteCoupon, uuid.UUID(owner), transaction)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete coupon: %w", err)
	}
	return nil
}

func insertCoupons(
	ctx context.Context,
	tx pgx.Tx,
	owner ledger.OwnerID,
	coupons []ledger.EntryCoupon,
) error {
	id := uuid.UUID(owner)
	err := restore(ctx, tx, "coupons", couponRestore, coupons,
		func(coupon *ledger.EntryCoupon) []any {
			return []any{id, coupon.TransactionID, coupon.Key, coupon.Store, coupon.Date.Time(), int64(coupon.Total)}
		})
	if err != nil {
		return err
	}
	return restore(ctx, tx, "coupon_items", itemRestore, linesOf(coupons),
		func(line *couponLine) []any {
			return []any{
				id, line.transactionID, line.position, line.Description, line.Code,
				int64(line.Quantity), line.Unit, int64(line.UnitPrice), int64(line.Total),
			}
		})
}

// couponLine is a row of the table of items.
type couponLine struct {
	*ledger.CouponItem

	transactionID uuid.UUID
	position      int
}

func linesOf(coupons []ledger.EntryCoupon) []couponLine {
	lines := make([]couponLine, 0, len(coupons)*expectedItems)
	for index := range coupons {
		coupon := &coupons[index]
		for position := range coupon.Items {
			lines = append(lines, couponLine{&coupon.Items[position], coupon.TransactionID, position})
		}
	}
	return lines
}

// collectCoupons puts the items of each coupon together: their rows are consecutive.
func collectCoupons(rows pgx.Rows) ([]ledger.EntryCoupon, error) {
	coupons := make([]ledger.EntryCoupon, 0, expectedItems)
	var (
		found    ledger.EntryCoupon
		boughtOn time.Time
		item     ledger.CouponItem
	)
	fields := []any{
		&found.TransactionID, &found.Key, &found.Store, &boughtOn, &found.Total,
		&item.Description, &item.Code, &item.Quantity, &item.Unit, &item.UnitPrice, &item.Total,
	}
	_, err := pgx.ForEachRow(rows, fields, func() error {
		if len(coupons) == 0 || coupons[len(coupons)-1].TransactionID != found.TransactionID {
			found.Date = calendar.DateOf(boughtOn)
			found.Items = make([]ledger.CouponItem, 0, expectedItems)
			coupons = append(coupons, found)
		}
		latest := &coupons[len(coupons)-1]
		latest.Items = append(latest.Items, item)
		return nil
	})
	return coupons, err
}
