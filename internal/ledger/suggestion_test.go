package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestUsualWordsSuggestACategory(t *testing.T) {
	suggestions := ledger.NewSuggestions(nil, ledger.AllCategories(nil))
	tests := []struct {
		description string
		direction   flow.Direction
		want        string
	}{
		{"UBER *TRIP 8842", flow.Expense, "transporte"},
		{"Uber Eats", flow.Expense, "alimentacao"},
		{"COMPRA CARTAO 1234 FARMÁCIA SÃO JOÃO", flow.Expense, "saude"},
		{"PÃO DE AÇÚCAR-0021", flow.Expense, "mercado"},
		{"MERCADO LIVRE", flow.Expense, "outro"},
		{"Salário", flow.Income, "salario"},
		{"Salário", flow.Expense, "outro"},
		{"Estorno farmácia", flow.Income, "outro"},
		{"Metropolitana", flow.Expense, "outro"},
		{"12345", flow.Expense, "outro"},
		{"", flow.Expense, "outro"},
	}
	for _, test := range tests {
		t.Run(test.description+" "+test.direction.String(), func(t *testing.T) {
			require.Equal(t, test.want, suggestions.For(test.description, test.direction).String())
		})
	}
}

func TestEveryKeywordBelongsToACategoryOfItsDirection(t *testing.T) {
	suggestions := ledger.NewSuggestions(nil, ledger.AllCategories(nil))
	words := map[flow.Direction][]string{
		flow.Expense: {
			"aluguel", "internet", "supermercado", "restaurante", "posto", "hospital", "escola", "creche", "petz",
			"roupas", "barbearia", "cinema", "netflix", "hotel", "iptu", "seguradora", "financiamento", "cdb",
		},
		flow.Income: {"folha de pagamento", "dividendos"},
	}
	suggested := make(map[category.ID]bool)
	for direction, samples := range words {
		for _, word := range samples {
			suggested[suggestions.For(word, direction)] = true
		}
	}
	// Nothing tells a present from any other purchase.
	for _, builtin := range category.Builtins() {
		if builtin.ID != category.Other && builtin.Label != "Presentes" {
			require.True(t, suggested[builtin.ID], builtin.Label)
		}
	}
}

func TestWhatThePersonDidWins(t *testing.T) {
	hobby := ledger.Category{ID: category.Custom(uuid.New()), Label: "Violão"}
	gone := ledger.Category{ID: category.Custom(uuid.New()), Label: "Antiga", Removed: true}
	pets := ledger.Category{ID: category.Custom(uuid.New()), Label: "pets"}
	transport, err := category.Parse("transporte")
	require.NoError(t, err)

	uses := []ledger.CategoryUse{
		{Description: "Loja 1", Direction: flow.Expense, Category: transport, Count: 2, Last: date(t, "2026-04-30")},
		{Description: "Loja 2", Direction: flow.Expense, Category: hobby.ID, Count: 3, Last: date(t, "2026-01-01")},
		{Description: "Posto", Direction: flow.Expense, Category: hobby.ID, Count: 1, Last: date(t, "2026-01-01")},
		{Description: "Posto!", Direction: flow.Expense, Category: transport, Count: 1, Last: date(t, "2026-01-02")},
		{Description: "Feira", Direction: flow.Expense, Category: gone.ID, Count: 9, Last: date(t, "2026-01-02")},
		{Description: "123", Direction: flow.Expense, Category: hobby.ID, Count: 9, Last: date(t, "2026-01-02")},
	}
	suggestions := ledger.NewSuggestions(uses, ledger.AllCategories([]ledger.Category{hobby, gone, pets}))

	require.Equal(t, hobby.ID, suggestions.For("LOJA 77", flow.Expense), "the most frequent one")
	require.Equal(t, category.Other, suggestions.For("LOJA 77", flow.Income), "learned from what goes out")
	require.Equal(t, transport, suggestions.For("posto", flow.Expense), "the latest one of a draw")
	require.Equal(t, category.Other, suggestions.For("feira", flow.Expense), "never a removed category")
	require.Equal(t, category.Other, suggestions.For("456", flow.Expense), "a number is not a name")
	require.Equal(t, pets.ID, suggestions.For("petz", flow.Expense), "the one that replaced the built-in")
}

// Banks add a number to the name of a store, and it changes every time.
func TestUsesOfTheSameStoreCountTogether(t *testing.T) {
	transport, leisure := categoryID(t, "transporte"), categoryID(t, "lazer")
	uses := []ledger.CategoryUse{
		{Description: "Loja Zeta", Direction: flow.Expense, Category: leisure, Count: 2, Last: date(t, "2026-04-30")},
		{Description: "LOJA ZETA 11", Direction: flow.Expense, Category: transport, Count: 1, Last: date(t, "2026-04-01")},
		{Description: "LOJA ZETA 12", Direction: flow.Expense, Category: transport, Count: 1, Last: date(t, "2026-04-02")},
		{Description: "LOJA *ZETA 13", Direction: flow.Expense, Category: transport, Count: 1, Last: date(t, "2026-04-03")},
	}
	categories := []ledger.Category{
		{ID: transport, Label: "Transporte"},
		{ID: leisure, Label: "Lazer"},
	}

	suggestions := ledger.NewSuggestions(uses, categories)

	require.Equal(t, transport, suggestions.For("Loja Zeta 99", flow.Expense))
}
