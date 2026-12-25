package ledger_test

import (
	"testing"
	"time"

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
	require.NotNil(t, history.Years)
	require.NotNil(t, history.Spending)
}

func TestYearsAreComparedByTheMonthsTheyHave(t *testing.T) {
	archive := ledger.Archive{ID: uuid.New(), Name: "old.xlsx", Origin: ledger.Import}
	january := calendar.MonthOf(time.Date(2025, time.January, 1, 0, 0, 0, 0, time.UTC))
	total := func(month calendar.Month, direction flow.Direction, amount money.Cents) ledger.ArchivedTotal {
		return ledger.ArchivedTotal{
			ArchiveID: archive.ID, Month: month, Category: categoryID(t, "outro"),
			Direction: direction, Amount: amount, Count: 1,
		}
	}

	history := ledger.ViewHistory([]ledger.Archive{archive}, []ledger.ArchivedTotal{
		total(january.AddMonths(12), flow.Income, 500),
		total(january.AddMonths(11), flow.Expense, 100),
		total(january, flow.Income, 1000),
		total(january.AddMonths(5), flow.Expense, 100),
	})

	require.Equal(t, []ledger.YearHistory{
		{
			Year: 2025, MonthCount: 3, MonthlyIncome: 333, MonthlyExpense: 66,
			Summary: ledger.Summary{Income: 1000, Expense: 200, Balance: 800, SpendingRate: 2000},
		},
		{
			Year: 2026, MonthCount: 1, MonthlyIncome: 500,
			Summary: ledger.Summary{Income: 500, Balance: 500},
		},
	}, history.Years)
}
