package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

func TestChangesSinceTheMonthBefore(t *testing.T) {
	person := newPerson(t)
	for day, amount := range map[string]int{"2026-03-10": 1000, "2026-03-20": 7000, "2026-04-10": 2500} {
		person.call(http.MethodPost, "/transactions", entry("Feira", "mercado", "saida", amount, day), http.StatusCreated)
	}

	changes := read[struct {
		Previous string `json:"previous_month"`
		Until    string
		Expense  struct {
			Difference int `json:"difference_cents"`
		}
		Categories []struct {
			Category string
			Total    int `json:"total_cents"`
		}
	}](t, person.call(http.MethodGet, "/months/2026-04/changes", nil, http.StatusOK))

	require.Equal(t, "2026-03", changes.Previous)
	require.Equal(t, today, changes.Until)
	require.Equal(t, 1500, changes.Expense.Difference)
	require.Len(t, changes.Categories, 1)
	require.Equal(t, 2500, changes.Categories[0].Total)
	person.call(http.MethodGet, "/months/x/changes", nil, http.StatusNotFound)
}
