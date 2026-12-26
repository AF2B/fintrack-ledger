package ledger_test

import (
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestSearchCountsEverythingAndListsTheLatest(t *testing.T) {
	const listed, matches = 200, 250
	first, err := calendar.ParseDate("2020-01-15")
	require.NoError(t, err)
	search := ledger.NewSearch(&ledger.Filter{Search: " farmácia "})

	for ago := range matches {
		entry := ledger.Entry{Description: "FARMACIA", Direction: flow.Expense, Amount: 100, Date: first.AddMonths(-ago)}
		search.Visit(&ledger.Transaction{Entry: entry})
		entry.Description = "Mercado"
		search.Visit(&ledger.Transaction{Entry: entry})
	}
	refund := ledger.Entry{Description: "Estorno", Note: "farmácia", Direction: flow.Income, Amount: 500}
	search.Visit(&ledger.Transaction{Entry: refund})

	found := search.Found()
	require.Equal(t, matches+1, found.Count)
	require.Len(t, found.Transactions, listed)
	require.Equal(t, first, found.Transactions[0].Date)
	require.Equal(t, money.Cents(matches*100), found.Summary.Expense)
	require.Equal(t, money.Cents(500), found.Summary.Income)
	require.Equal(t, money.Cents(500-matches*100), found.Summary.Balance)
}

// A search of one month and the page of that month agree.
func FuzzSearchAgreesWithTheMonth(f *testing.F) {
	f.Add("Farmácia", "remédio", "farm")
	f.Fuzz(func(t *testing.T, description, note, text string) {
		filter := &ledger.Filter{Search: text}
		transactions := []ledger.Transaction{
			{Description: description, Note: note, Direction: flow.Expense, Amount: 1},
			{Description: note, Direction: flow.Income, Amount: 2},
		}
		search := ledger.NewSearch(filter)
		for index := range transactions {
			search.Visit(&transactions[index])
		}
		view := ledger.ViewMonth(calendar.Month{}, transactions, filter)
		require.Equal(t, view.Transactions, search.Found().Transactions)
		require.Equal(t, ledger.Summarize(view.Transactions), search.Found().Summary)
	})
}
