package ledger_test

import (
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestCompareMonths(t *testing.T) {
	previous := []ledger.Transaction{
		transaction(t, "Mercado", "mercado", flow.Expense, 30000, "2026-03-05"),
		transaction(t, "Aluguel", "moradia", flow.Expense, 90000, "2026-03-10"),
		transaction(t, "Uber", "transporte", flow.Expense, 5000, "2026-03-31"),
	}
	current := []ledger.Transaction{
		transaction(t, "Salário", "salario", flow.Income, 500000, "2026-04-05"),
		transaction(t, "Mercado", "mercado", flow.Expense, 42000, "2026-04-05"),
		transaction(t, "Aluguel", "moradia", flow.Expense, 90000, "2026-04-10"),
		transaction(t, "Cinema", "lazer", flow.Expense, 2000, "2026-04-20"),
	}
	groceries := ledger.CategoryChange{
		Category: categoryID(t, "mercado"), Total: 42000, Previous: 30000, Difference: 12000,
	}
	rides := ledger.CategoryChange{
		Category: categoryID(t, "transporte"), Previous: 5000, Difference: -5000,
	}
	cinema := ledger.CategoryChange{
		Category: categoryID(t, "lazer"), Total: 2000, Difference: 2000,
	}

	t.Run("a month that is over counts whole", func(t *testing.T) {
		changes := ledger.CompareMonths(april(t), current, previous, date(t, "2026-05-02"))
		require.Equal(t, "2026-03", changes.Previous.String())
		require.Nil(t, changes.Until)
		require.Equal(t, ledger.Change{Total: 134000, Previous: 125000, Difference: 9000}, changes.Expense)
		require.Equal(t, []ledger.CategoryChange{groceries, rides, cinema}, changes.Categories)
	})
	t.Run("the month going on counts until today", func(t *testing.T) {
		changes := ledger.CompareMonths(april(t), current, previous, date(t, "2026-04-15"))
		require.Equal(t, "2026-04-15", changes.Until.String())
		require.Equal(t, ledger.Change{Total: 132000, Previous: 120000, Difference: 12000}, changes.Expense)
		require.Equal(t, []ledger.CategoryChange{groceries}, changes.Categories)
	})
	t.Run("the last day makes the month whole", func(t *testing.T) {
		changes := ledger.CompareMonths(april(t), current, previous, date(t, "2026-04-30"))
		require.Nil(t, changes.Until)
		require.Equal(t, money.Cents(125000), changes.Expense.Previous)
	})
	t.Run("nothing to compare", func(t *testing.T) {
		changes := ledger.CompareMonths(april(t), nil, nil, date(t, "2026-04-15"))
		require.Zero(t, changes.Expense)
		require.NotNil(t, changes.Categories)
	})
}

// The changes of the categories always explain the whole difference.
func TestChangesAddUpOnEveryDay(t *testing.T) {
	builtins := category.Builtins()
	const days = 30
	current := make([]ledger.Transaction, 0, days)
	previous := make([]ledger.Transaction, 0, days)
	for day := range days {
		code := builtins[day%len(builtins)].ID.String()
		other := builtins[day*7%len(builtins)].ID.String()
		amount := money.Cents(100 + day*day)
		current = append(current, transaction(t, "a", code, flow.Expense, amount, april(t).Day(day+1).String()))
		previous = append(previous, transaction(
			t, "b", other, flow.Expense, amount*2, april(t).AddMonths(-1).Day(day+1).String(),
		))
	}
	for day := range days {
		changes := ledger.CompareMonths(april(t), current, previous, april(t).Day(day+1))
		var sum money.Cents
		for _, change := range changes.Categories {
			sum += change.Difference
		}
		require.Equal(t, changes.Expense.Difference, sum)
		require.Equal(t, changes.Expense.Total-changes.Expense.Previous, sum)
	}
}
