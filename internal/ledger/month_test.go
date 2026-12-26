package ledger_test

import (
	"testing"

	"github.com/google/go-cmp/cmp"
	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestViewMonth(t *testing.T) {
	transactions := []ledger.Transaction{
		transaction(t, "Salário", "outro", flow.Income, 100000, "2026-04-05"),
		transaction(t, "Mercado", "alimentacao", flow.Expense, 30000, "2026-04-05"),
		transaction(t, "Restaurante", "alimentacao", flow.Expense, 10000, "2026-04-10"),
		transaction(t, "Uber", "transporte", flow.Expense, 10000, "2026-04-20"),
	}

	view := ledger.ViewMonth(april(t), transactions, &ledger.Filter{})

	require.Equal(t, 4, view.Count)
	require.Equal(t, transactions, view.Transactions)
	require.Equal(t, ledger.Summary{
		Income: 100000, Expense: 50000, Balance: 50000, SpendingRate: 5000,
	}, view.Summary)
	wantSpending := []ledger.CategoryTotal{
		{Category: categoryID(t, "alimentacao"), Total: 40000, Share: 8000},
		{Category: categoryID(t, "transporte"), Total: 10000, Share: 2000},
	}
	if diff := cmp.Diff(wantSpending, view.Spending, cmp.Comparer(sameCategory)); diff != "" {
		t.Fatalf("spending (-want +got):\n%s", diff)
	}
	require.Equal(t, []ledger.BalancePoint{
		{Date: date(t, "2026-04-05"), Balance: 70000},
		{Date: date(t, "2026-04-10"), Balance: 60000},
		{Date: date(t, "2026-04-20"), Balance: 50000},
	}, view.Balance)
}

func TestFilterListsWithoutChangingTheTotals(t *testing.T) {
	transactions := []ledger.Transaction{
		transaction(t, "Salário", "outro", flow.Income, 100000, "2026-04-05"),
		transaction(t, "Mercado", "alimentacao", flow.Expense, 30000, "2026-04-10"),
		transaction(t, "Uber", "transporte", flow.Expense, 10000, "2026-04-20"),
	}
	tests := []struct {
		name   string
		filter ledger.Filter
		want   []string
	}{
		{"search ignores case", ledger.Filter{Search: " MERC "}, []string{"Mercado"}},
		{"category", ledger.Filter{Category: categoryID(t, "transporte")}, []string{"Uber"}},
		{"direction", ledger.Filter{Direction: flow.Income}, []string{"Salário"}},
		{"both days are included", ledger.Filter{From: date(t, "2026-04-10"), To: date(t, "2026-04-20")}, []string{"Mercado", "Uber"}},
		{"nothing", ledger.Filter{Search: "x"}, []string{}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			view := ledger.ViewMonth(april(t), transactions, &test.filter)

			names := make([]string, 0, len(view.Transactions))
			for _, listed := range view.Transactions {
				names = append(names, listed.Description)
			}
			require.Equal(t, test.want, names)
			require.Equal(t, 3, view.Count)
			require.Equal(t, money.Cents(60000), view.Summary.Balance)
		})
	}
}

func TestEmptyMonthHasEmptyLists(t *testing.T) {
	view := ledger.ViewMonth(april(t), nil, &ledger.Filter{})

	require.NotNil(t, view.Transactions)
	require.NotNil(t, view.Spending)
	require.NotNil(t, view.Balance)
	require.Zero(t, view.Summary)
}

func FuzzSpendingAddsUpToTheExpenses(f *testing.F) {
	f.Add([]byte{1, 2, 3})
	f.Fuzz(func(t *testing.T, seed []byte) {
		builtins := category.Builtins()
		transactions := make([]ledger.Transaction, 0, len(seed))
		for _, value := range seed {
			direction := flow.Expense
			if value%3 == 0 {
				direction = flow.Income
			}
			transactions = append(transactions, transaction(
				t, "x", builtins[int(value)%len(builtins)].ID.String(), direction, money.Cents(value)+1, "2026-04-01",
			))
		}
		view := ledger.ViewMonth(april(t), transactions, &ledger.Filter{})

		var spent money.Cents
		for _, total := range view.Spending {
			spent += total.Total
		}
		require.Equal(t, view.Summary.Expense, spent)
		require.Equal(t, view.Summary.Income-view.Summary.Expense, view.Summary.Balance)
		if len(view.Balance) > 0 {
			require.Equal(t, view.Summary.Balance, view.Balance[len(view.Balance)-1].Balance)
		}
	})
}

func transaction(
	t *testing.T,
	description, categoryCode string,
	direction flow.Direction,
	amount money.Cents,
	day string,
) ledger.Transaction {
	t.Helper()
	return ledger.Transaction{
		ID:          uuid.New(),
		Description: description,
		Category:    categoryID(t, categoryCode),
		Direction:   direction,
		Amount:      amount,
		Date:        date(t, day),
	}
}

func sameCategory(left, right category.ID) bool { return left == right }

func categoryID(t *testing.T, code string) category.ID {
	t.Helper()
	id, err := category.Parse(code)
	require.NoError(t, err)
	return id
}

func date(t *testing.T, text string) calendar.Date {
	t.Helper()
	parsed, err := calendar.ParseDate(text)
	require.NoError(t, err)
	return parsed
}

func april(t *testing.T) calendar.Month {
	t.Helper()
	parsed, err := calendar.ParseMonth("2026-04")
	require.NoError(t, err)
	return parsed
}

func TestSearchAlsoReadsTheNote(t *testing.T) {
	entries := []ledger.Transaction{
		{Description: "Loja 42", Note: "Presente da Mãe"},
		{Description: "Mãe", Note: ""},
		{Description: "Mercado", Note: "feira"},
	}
	view := ledger.ViewMonth(calendar.Month{}, entries, &ledger.Filter{Search: "mae"})

	require.Equal(t, entries[:2], view.Transactions)
}

func TestSearchForgivesAccents(t *testing.T) {
	entries := []ledger.Transaction{
		{Description: "Farmácia São João"},
		{Description: "Padaria"},
	}
	for search, want := range map[string]int{
		"farmacia": 1, "FARMÁCIA": 1, "sao joao": 1, "Sa\u0303o": 1,
		"padária": 1, "a": 2, "": 2, "mercado": 0,
	} {
		view := ledger.ViewMonth(entries[0].Date.Month(), entries, &ledger.Filter{Search: search})
		require.Len(t, view.Transactions, want, search)
	}
}
