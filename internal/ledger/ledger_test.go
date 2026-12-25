package ledger_test

import (
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestNormalizedTrims(t *testing.T) {
	entry := transaction(t, "  Mercado ", "alimentacao", flow.Expense, 1, "2026-04-05").Entry
	entry.Note = " x "

	normalized, err := entry.Normalized()

	require.NoError(t, err)
	require.Equal(t, "Mercado", normalized.Description)
	require.Equal(t, "x", normalized.Note)
}

func TestNormalizedReportsEveryInvalidField(t *testing.T) {
	entry := ledger.Entry{Note: strings.Repeat("x", 1001)}
	_, err := entry.Normalized()

	require.ErrorIs(t, err, ledger.ErrInvalid)
	for _, field := range []string{"description", "note", "category", "direction", "amount_cents", "date"} {
		require.ErrorContains(t, err, field)
	}
}

func TestNormalizedLimitsTheAmount(t *testing.T) {
	entry := transaction(t, "x", "outro", flow.Expense, money.MaxAmount, "2026-04-05").Entry
	_, err := entry.Normalized()
	require.NoError(t, err)

	for _, amount := range []money.Cents{-1, 0, money.MaxAmount + 1} {
		entry.Amount = amount
		_, err = entry.Normalized()
		require.ErrorIs(t, err, ledger.ErrInvalid)
	}
}
