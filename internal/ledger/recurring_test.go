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
