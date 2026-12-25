package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestOriginRoundTrip(t *testing.T) {
	for _, origin := range []ledger.Origin{ledger.Closing, ledger.Import} {
		parsed, err := ledger.ParseOrigin(origin.String())
		require.NoError(t, err)
		require.Equal(t, origin, parsed)
	}
	_, err := ledger.ParseOrigin("x")
	require.ErrorIs(t, err, ledger.ErrUnknownOrigin)
}

func TestViewHistory(t *testing.T) {
	first, second := uuid.New(), uuid.New()
	april, may := april(t), april(t).AddMonths(1)
	archives := []ledger.Archive{
		{ID: first, Name: "2026-04.xlsx", Origin: ledger.Closing, Month: &april},
		{ID: second, Name: "old.xlsx", Origin: ledger.Import},
	}
	total := func(archive uuid.UUID, month calendar.Month, code string, direction flow.Direction, amount money.Cents) ledger.ArchivedTotal {
		return ledger.ArchivedTotal{
			ArchiveID: archive, Month: month, Category: categoryID(t, code),
			Direction: direction, Amount: amount, Count: 1,
		}
	}

	history := ledger.ViewHistory(archives, []ledger.ArchivedTotal{
		total(second, may, "outro", flow.Expense, 3000),
		total(second, may, "lazer", flow.Expense, 1000),
		total(first, april, "outro", flow.Income, 10000),
		total(first, april, "lazer", flow.Expense, 2000),
	})

	require.Equal(t, 4, history.Count)
	require.Equal(t, money.Cents(4000), history.Summary.Balance)
	require.Equal(t, money.Cents(8000), history.Archives[0].Summary.Balance)
	require.Equal(t, 2, history.Archives[1].Count)
	require.Equal(t, []calendar.Month{april, may}, []calendar.Month{history.Months[0].Month, history.Months[1].Month})
	require.Equal(t, money.Cents(8000), history.Months[0].Accumulated)
	require.Equal(t, money.Cents(4000), history.Months[1].Accumulated)
	require.Equal(t, money.Cents(3000), history.Spending[0].Total)
}

func TestEmptyHistoryHasEmptyLists(t *testing.T) {
	history := ledger.ViewHistory(nil, nil)

	require.NotNil(t, history.Archives)
	require.NotNil(t, history.Months)
	require.NotNil(t, history.Spending)
}
