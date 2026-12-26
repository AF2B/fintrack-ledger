package ledger_test

import (
	"slices"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestInstallmentsKeepTheTotalAndTheDay(t *testing.T) {
	entries, err := planEntry(t, 10000, "2026-01-31").Installments(3)

	require.NoError(t, err)
	require.Equal(t, []money.Cents{3333, 3333, 3334},
		[]money.Cents{entries[0].Amount, entries[1].Amount, entries[2].Amount})
	require.Equal(t, []string{"2026-01-31", "2026-02-28", "2026-03-31"},
		[]string{entries[0].Date.String(), entries[1].Date.String(), entries[2].Date.String()})
}

func TestInstallmentsRefuse(t *testing.T) {
	for _, count := range []int{-1, 0, 1, 121} {
		_, err := planEntry(t, 100000, "2026-01-01").Installments(count)
		require.ErrorIs(t, err, ledger.ErrInvalid)
	}
	_, err := planEntry(t, 2, "2026-01-01").Installments(3)
	require.ErrorContains(t, err, "amount_cents")

	// A backup could not read a later date back.
	_, err = planEntry(t, 100, "2200-11-30").Installments(2)
	require.NoError(t, err)
	_, err = planEntry(t, 100, "2200-11-30").Installments(3)
	require.ErrorContains(t, err, "date")
}

func TestIncomeIsNotACommitment(t *testing.T) {
	sale := plan(t, 60000, "2026-04-10", 6)
	for index := range sale {
		sale[index].Direction = flow.Income
	}
	purchase := plan(t, 20000, "2026-04-10", 2)

	plans := ledger.OpenPlans(append(sale, purchase...), date(t, "2026-04-15"))

	require.Len(t, plans.Plans, 2)
	require.Equal(t, money.Cents(10000), plans.Committed)
	require.Equal(t, money.Cents(10000), plans.CommittedSoon)
}

func TestOpenPlans(t *testing.T) {
	open := plan(t, 60000, "2026-02-10", 6)
	finished := plan(t, 20000, "2026-01-10", 2)

	plans := ledger.OpenPlans(append(finished, open...), date(t, "2026-04-15"))

	require.Len(t, plans.Plans, 1)
	got := plans.Plans[0]
	require.Equal(t, open[0].Installment.PlanID, got.ID)
	require.Equal(t, 3, got.PaidCount)
	require.Equal(t, 3, got.RemainingCount)
	require.Equal(t, money.Cents(30000), got.Remaining)
	require.Equal(t, money.Cents(60000), got.Total)
	require.Equal(t, "2026-05", got.Next.String())
	require.Equal(t, money.Cents(30000), plans.Committed)

	long := ledger.OpenPlans(plan(t, 120000, "2026-04-10", 12), date(t, "2026-04-15"))
	require.Equal(t, money.Cents(110000), long.Committed)
	require.Equal(t, money.Cents(30000), long.CommittedSoon)
}

// A deleted installment is not a paid one.
func TestADeletedInstallmentIsNotPaid(t *testing.T) {
	members := plan(t, 100000, "2026-02-10", 10)
	without := func(numbers ...int) ledger.Plan {
		kept := make([]ledger.Transaction, 0, len(members))
		for index := range members {
			if !slices.Contains(numbers, members[index].Installment.Number) {
				kept = append(kept, members[index])
			}
		}
		return ledger.OpenPlans(kept, date(t, "2026-04-15")).Plans[0]
	}

	require.Equal(t, 3, without().PaidCount)
	require.Equal(t, 3, without(10).PaidCount)
	require.Equal(t, 6, without(10).RemainingCount)
	require.Equal(t, 3, without(5, 7).PaidCount)
	require.Equal(t, 3, without(1).PaidCount, "one from the past was paid before it was deleted")

	members[9].Date = date(t, "2026-04-01")
	require.Equal(t, 4, without(8).PaidCount, "the last one was paid before the others")
}

func TestAClosedMonthKeepsItsInstallment(t *testing.T) {
	members := plan(t, 60000, "2026-04-10", 6)
	members[1].Archived = true

	open := ledger.OpenPlans(members, date(t, "2026-04-15"))

	require.Equal(t, 4, open.Plans[0].RemainingCount)
	require.Equal(t, money.Cents(40000), open.Committed)
	settlement, err := ledger.Settle(members, date(t, "2026-04-15"))
	require.NoError(t, err)
	require.Equal(t, money.Cents(50000), settlement.Paid.Amount)
	require.NotContains(t, settlement.Removed, members[1].ID)
}

func TestSettle(t *testing.T) {
	tests := []struct {
		name        string
		today       string
		wantPaid    int
		wantAmount  money.Cents
		wantRemoved int
	}{
		{"with an installment this month", "2026-03-20", 1, 20000, 1},
		{"before the first installment", "2026-01-05", 0, 30000, 2},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			members := plan(t, 30000, "2026-02-10", 3)

			settlement, err := ledger.Settle(members, date(t, test.today))

			require.NoError(t, err)
			require.Equal(t, members[test.wantPaid].ID, settlement.Paid.ID)
			require.Equal(t, test.wantAmount, settlement.Paid.Amount)
			require.Equal(t, test.today, settlement.Paid.Date.String())
			require.Equal(t, "Compra [QUITADO]", settlement.Paid.Description)
			require.Nil(t, settlement.Paid.Installment)
			require.Len(t, settlement.Removed, test.wantRemoved)
		})
	}
	_, err := ledger.Settle(plan(t, 30000, "2026-02-10", 3), date(t, "2026-04-30"))
	require.ErrorIs(t, err, ledger.ErrNothingAhead)
}

// A backup could not read a larger amount back.
func TestSettleRefusesMoreThanAnEntryCanHave(t *testing.T) {
	members := plan(t, 300, "2026-02-10", 3)
	members[1].Amount = money.MaxAmount - members[2].Amount

	settlement, err := ledger.Settle(members[1:], date(t, "2026-02-20"))
	require.NoError(t, err)
	require.Equal(t, money.MaxAmount, settlement.Paid.Amount)

	_, err = ledger.Settle(members, date(t, "2026-02-20"))
	require.Equal(t, []string{"amount_cents"}, ledger.InvalidFields(err))
}

func TestAnticipate(t *testing.T) {
	members := plan(t, 30000, "2026-02-10", 3)

	next, err := ledger.Anticipate(members, 0, date(t, "2026-02-20"))
	require.NoError(t, err)
	require.Equal(t, members[1].ID, next.ID)
	require.Equal(t, "2026-02-20", next.Date.String())
	require.Equal(t, "Compra [ANTECIPADA]", next.Description)

	_, err = ledger.Anticipate(members, 0, date(t, "2026-04-01"))
	require.ErrorIs(t, err, ledger.ErrNothingAhead)
}

func FuzzSettleKeepsTheTotal(f *testing.F) {
	f.Add(uint32(10000), uint8(3), int8(1))
	f.Fuzz(func(t *testing.T, amount uint32, count uint8, shift int8) {
		if count < ledger.MinInstallments || count > ledger.MaxInstallments || amount < uint32(count) {
			return
		}
		members := plan(t, money.Cents(amount), "2026-01-31", int(count))
		today := date(t, "2026-01-31").AddMonths(int(shift))

		settlement, err := ledger.Settle(members, today)
		if err != nil {
			require.ErrorIs(t, err, ledger.ErrNothingAhead)
			return
		}
		after := settlement.Paid.Amount
		gone := map[uuid.UUID]bool{settlement.Paid.ID: true}
		for _, id := range settlement.Removed {
			gone[id] = true
		}
		for index := range members {
			if !gone[members[index].ID] {
				after += members[index].Amount
			}
		}
		require.Equal(t, money.Cents(amount), after)
	})
}

func planEntry(t *testing.T, amount money.Cents, day string) *ledger.Entry {
	t.Helper()
	planned := transaction(t, "Compra", "outro", flow.Expense, amount, day)
	return &planned.Entry
}

func plan(
	t *testing.T,
	amount money.Cents,
	day string,
	count int,
) []ledger.Transaction {
	t.Helper()
	entries, err := planEntry(t, amount, day).Installments(count)
	require.NoError(t, err)
	id := uuid.New()
	members := make([]ledger.Transaction, count)
	for index := range entries {
		members[index] = ledger.Transaction{
			Entry:       entries[index],
			ID:          uuid.New(),
			Installment: &ledger.Installment{PlanID: id, Number: index + 1, Count: count},
		}
	}
	return members
}
