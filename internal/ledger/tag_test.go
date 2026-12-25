package ledger_test

import (
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestTagsOfANote(t *testing.T) {
	tests := []struct {
		name string
		note string
		want []string
	}{
		{"none", "dividido com a família", nil},
		{"one", "hotel #férias", []string{"férias"}},
		{"many, in order", "#Praia e #casa-nova, #bebê_2027.", []string{"praia", "casa-nova", "bebê_2027"}},
		{"repeated, with or without accents", "#férias #FERIAS", []string{"férias"}},
		{"glued to each other", "#a#b", []string{"a"}},
		{"number of an order", "pedido #123", []string{}},
		{"in the middle of a word", "c#sharp", []string{}},
		{"mark alone", "# #", []string{}},
		{"doubled mark", "##obra", []string{"obra"}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			require.Equal(t, test.want, (&ledger.Entry{Note: test.note}).Tags())
		})
	}
}

func TestTagsOfAMonth(t *testing.T) {
	transactions := []ledger.Transaction{
		transaction(t, "Hotel", "viagem", flow.Expense, 50000, "2026-04-05"),
		transaction(t, "Reembolso", "outro", flow.Income, 10000, "2026-04-06"),
		transaction(t, "Tinta", "moradia", flow.Expense, 7000, "2026-04-07"),
		transaction(t, "Mercado", "mercado", flow.Expense, 3000, "2026-04-08"),
	}
	transactions[0].Note = "#Férias"
	transactions[1].Note = "#ferias #trabalho"
	transactions[2].Note = "#casa"

	view := ledger.ViewMonth(april(t), transactions, &ledger.Filter{Tag: "FERIAS"})

	require.Len(t, view.Transactions, 2)
	require.Equal(t, []ledger.TagTotal{
		{Tag: "férias", Count: 2, Income: 10000, Expense: 50000},
		{Tag: "trabalho", Count: 1, Income: 10000},
		{Tag: "casa", Count: 1, Expense: 7000},
	}, view.Tags)
	require.Empty(t, ledger.ViewMonth(april(t), transactions, &ledger.Filter{Tag: "fer"}).Transactions)
	require.NotNil(t, ledger.ViewMonth(april(t), nil, &ledger.Filter{}).Tags)
}

func FuzzTagsReadBack(f *testing.F) {
	f.Add("hotel #férias, #casa-nova")
	f.Add("##a#b #1")
	f.Fuzz(func(t *testing.T, note string) {
		tags := (&ledger.Entry{Note: note}).Tags()
		if len(tags) == 0 {
			return
		}
		rewritten := "#" + strings.Join(tags, " #")
		require.Equal(t, tags, (&ledger.Entry{Note: rewritten}).Tags())
	})
}
