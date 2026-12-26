package ledger_test

import (
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestRecurringFitsShortMonths(t *testing.T) {
	rent := recurring(t)
	february, err := calendar.ParseMonth("2026-02")
	require.NoError(t, err)

	require.Equal(t, "2026-02-28", rent.In(february).Date.String())
	require.Equal(t, "2026-04-30", rent.In(april(t)).Date.String())
}

func TestRecurringNormalized(t *testing.T) {
	rent := recurring(t)
	normalized, err := rent.Normalized()
	require.NoError(t, err)
	require.Equal(t, "Aluguel", normalized.Description)

	for _, day := range []int{0, 32} {
		rent.Day = day
		_, err = rent.Normalized()
		require.ErrorContains(t, err, "day")
	}
}

func TestRecurringSummary(t *testing.T) {
	rent, pay := *recurring(t), *recurring(t)
	pay.Direction, pay.Amount = flow.Income, 600000

	summary := ledger.SummarizeRecurring([]ledger.Recurring{
		{RecurringInput: rent}, {RecurringInput: rent}, {RecurringInput: pay},
	})

	require.Equal(t, ledger.Summary{
		Income: 600000, Expense: 300000, Balance: 300000, SpendingRate: 5000,
	}, summary)
	require.Zero(t, ledger.SummarizeRecurring(nil))
}

func recurring(t *testing.T) *ledger.RecurringInput {
	t.Helper()
	return &ledger.RecurringInput{
		Description: " Aluguel ",
		Category:    categoryID(t, "moradia"),
		Direction:   flow.Expense,
		Amount:      150000,
		Day:         31,
	}
}
