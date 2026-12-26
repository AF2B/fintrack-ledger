package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

func TestSearchLooksInEveryMonth(t *testing.T) {
	person := newPerson(t)
	for _, day := range []string{"2025-01-10", "2026-03-10", "2026-04-10"} {
		person.call(http.MethodPost, "/transactions", entry("Farmácia", "saude", "saida", 1000, day), http.StatusCreated)
		person.call(http.MethodPost, "/transactions", entry("Mercado", "mercado", "saida", 5000, day), http.StatusCreated)
	}
	person.call(http.MethodPost, "/months/2025-01/close", nil, http.StatusNoContent)
	person.upload(http.StatusNoContent, map[string][]byte{
		"antigo.csv": []byte("Data;Descrição;Valor\n10/04/2024;Farmácia;-1,00\n"),
	})

	search := func(query string) monthBody {
		return read[monthBody](t, person.call(http.MethodGet, "/transactions/search?"+query, nil, http.StatusOK))
	}
	found := search("search=farmacia")
	require.Equal(t, 3, found.Count, "an imported file is in no month")
	require.Equal(t, -3000, found.Summary.Balance)
	require.Equal(t, "2026-04-10", found.Transactions[0].Date)
	require.Equal(t, "2025-01-10", found.Transactions[2].Date)

	require.Equal(t, 2, search("category=mercado&from=2026-01-01").Count)
	require.Empty(t, search("search=nada").Transactions)
	person.call(http.MethodGet, "/transactions/search?direction=x", nil, http.StatusBadRequest)
	other := read[monthBody](t, person.another().call(
		http.MethodGet, "/transactions/search?search=farmacia", nil, http.StatusOK,
	))
	require.Zero(t, other.Count)
}
