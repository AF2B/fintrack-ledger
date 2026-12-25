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
	insertInstallment = `
INSERT INTO transactions (
    owner_id, plan_id, installment_number, installment_count,
    description, category, direction, amount_cents, occurred_on, note, account_id
)
VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11)`

	// selectPlanRequest also finds what is in a closed month.
	selectPlanRequest = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND plan_id = $2
ORDER BY installment_number`

	selectInstallments = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND plan_id IS NOT NULL
ORDER BY plan_id, installment_number`

	selectPlan = `
SELECT ` + transactionColumns + `
FROM transactions
WHERE owner_id = $1 AND plan_id = $2 AND archive_id IS NULL
ORDER BY occurred_on, id`

	settleInstallment = `
UPDATE transactions
SET description = $3, amount_cents = $4, occurred_on = $5,
    plan_id = NULL, installment_number = NULL, installment_count = NULL
WHERE owner_id = $1 AND id = $2`

	rescheduleInstallment = `
UPDATE transactions
SET description = $3, occurred_on = $4
WHERE owner_id = $1 AND id = $2`

	deleteInstallments = `DELETE FROM transactions WHERE owner_id = $1 AND id = ANY($2)`

	deletePlan = `DELETE FROM transactions WHERE owner_id = $1 AND plan_id = $2 AND archive_id IS NULL`
)

// CreatePlan records the installments of one plan, in order. A repeated request
// records nothing.
//
// Parameters:
//   - ctx: bounds the write
//   - owner: person the plan belongs to
//   - requestID: names the request and then the plan, or nil when the client
//     cannot repeat it
//   - installments: entries of the plan, already normalized
//
// The error is [ledger.ErrAlreadySent] when the first request had another
// content, and [ledger.ErrMonthClosed] when one of the months is closed.
func (s *Store) CreatePlan(
	ctx context.Context,
	owner ledger.OwnerID,
	requestID *uuid.UUID,
	installments []ledger.Entry,
) error {
	planID, err := uuid.NewV7()
	if err != nil {
		return fmt.Errorf("generate plan ID: %w", err)
	}
	if requestID != nil {
		planID = *requestID
	}
	err = s.write(ctx, owner, func(tx pgx.Tx) error {
		recorded, err := recordedBefore(ctx, tx, selectPlanRequest, owner, requestID, installments)
		if err != nil || len(recorded) > 0 {
			return err
		}
		if err := checkLinks(ctx, tx, owner, &installments[0]); err != nil {
			return err
		}
		months := make([]calendar.Month, len(installments))
		for index := range installments {
			months[index] = installments[index].Date.Month()
		}
		if err := checkOpen(ctx, tx, owner, months...); err != nil {
			return err
		}
		batch := &pgx.Batch{}
		for index := range installments {
			batch.Queue(insertInstallment, entryArguments(
				&installments[index], uuid.UUID(owner), planID, index+1, len(installments),
			)...)
		}
		return tx.SendBatch(ctx, batch).Close()
	})
	if err != nil {
		return fmt.Errorf("create plan: %w", err)
	}
	return nil
}

// Installments returns every installment of the owner.
func (s *Store) Installments(ctx context.Context, owner ledger.OwnerID) ([]ledger.Transaction, error) {
	rows, err := s.pool.Query(ctx, selectInstallments, uuid.UUID(owner))
	if err != nil {
		return nil, fmt.Errorf("query installments: %w", err)
	}
	installments, err := pgx.CollectRows(rows, scanTransaction)
	if err != nil {
		return nil, fmt.Errorf("read installments: %w", err)
	}
	return installments, nil
}

// SettlePlan applies [ledger.Settle] to a plan.
func (s *Store) SettlePlan(
	ctx context.Context,
	owner ledger.OwnerID,
	planID uuid.UUID,
	today calendar.Date,
) error {
	err := s.changePlan(ctx, owner, planID, func(tx pgx.Tx, plan []ledger.Transaction) error {
		if err := checkOpen(ctx, tx, owner, today.Month()); err != nil {
			return err
		}
		settlement, err := ledger.Settle(plan, today)
		if err != nil {
			return err
		}
		if _, err := tx.Exec(ctx, deleteInstallments, uuid.UUID(owner), settlement.Removed); err != nil {
			return err
		}
		paid := &settlement.Paid
		_, err = tx.Exec(ctx, settleInstallment,
			uuid.UUID(owner), paid.ID, paid.Description, int64(paid.Amount), paid.Date.Time())
		return err
	})
	if err != nil {
		return fmt.Errorf("settle plan: %w", err)
	}
	return nil
}

// AnticipateInstallment applies [ledger.Anticipate] to a plan.
func (s *Store) AnticipateInstallment(
	ctx context.Context,
	owner ledger.OwnerID,
	planID uuid.UUID,
	seenAhead int,
	today calendar.Date,
) error {
	err := s.changePlan(ctx, owner, planID, func(tx pgx.Tx, plan []ledger.Transaction) error {
		if err := checkOpen(ctx, tx, owner, today.Month()); err != nil {
			return err
		}
		next, err := ledger.Anticipate(plan, seenAhead, today)
		if err != nil {
			return err
		}
		_, err = tx.Exec(ctx, rescheduleInstallment,
			uuid.UUID(owner), next.ID, next.Description, next.Date.Time())
		return err
	})
	if err != nil {
		return fmt.Errorf("anticipate installment: %w", err)
	}
	return nil
}

// DeletePlan removes the installments of a plan that are not in a closed month.
func (s *Store) DeletePlan(
	ctx context.Context,
	owner ledger.OwnerID,
	planID uuid.UUID,
) error {
	err := s.changePlan(ctx, owner, planID, func(tx pgx.Tx, _ []ledger.Transaction) error {
		_, err := tx.Exec(ctx, deletePlan, uuid.UUID(owner), planID)
		return err
	})
	if err != nil {
		return fmt.Errorf("delete plan: %w", err)
	}
	return nil
}

// changePlan reads the installments of a plan that are not in a closed month and
// changes them in the same transaction.
func (s *Store) changePlan(
	ctx context.Context,
	owner ledger.OwnerID,
	planID uuid.UUID,
	change func(tx pgx.Tx, plan []ledger.Transaction) error,
) error {
	return s.write(ctx, owner, func(tx pgx.Tx) error {
		rows, err := tx.Query(ctx, selectPlan, uuid.UUID(owner), planID)
		if err != nil {
			return err
		}
		plan, err := pgx.CollectRows(rows, scanTransaction)
		if err != nil {
			return err
		}
		if len(plan) == 0 {
			return ledger.ErrNotFound
		}
		return change(tx, plan)
	})
}
