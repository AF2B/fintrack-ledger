package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"
)

// ids returns the entries of April.
func (p person) ids() []string {
	p.t.Helper()
	transactions := p.month("2026-04").Transactions
	ids := make([]string, len(transactions))
	for index := range transactions {
		ids[index] = transactions[index].ID
	}
	return ids
}

func TestSeveralEntriesChangeAtOnce(t *testing.T) {
	person := newPerson(t)
	for _, name := range []string{"a", "b", "c"} {
		person.call(http.MethodPost, "/transactions", entry(name, "outro", "saida", 100, today), http.StatusCreated)
	}
	before := person.month("2026-04")
	ids := person.ids()
	chosen := []string{ids[0], ids[1], ids[0]}

	person.call(http.MethodPost, "/transactions/category", object{"ids": chosen, "category": "lazer"}, http.StatusNoContent)
	changed := person.call(http.MethodGet, "/transactions?month=2026-04&category=lazer", nil, http.StatusOK)
	require.Len(t, read[struct{ Transactions []struct{ ID string } }](t, changed).Transactions, 2)
	person.call(http.MethodPost, "/transactions/category", object{"ids": ids, "category": "outro"}, http.StatusNoContent)

	person.call(http.MethodPost, "/transactions/delete", object{"ids": chosen}, http.StatusNoContent)
	require.Equal(t, ids[2:], person.ids())
	person.call(http.MethodPost, "/transactions/restore", object{"ids": chosen}, http.StatusNoContent)
	require.Equal(t, before, person.month("2026-04"))
}

func TestSeveralEntriesChangeTogetherOrNotAtAll(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("a", "outro", "saida", 100, today), http.StatusCreated)
	mine := person.ids()
	withUnknown := append([]string{uuid.NewString()}, mine...)
	before := person.month("2026-04")

	for _, path := range []string{"/transactions/category", "/transactions/delete", "/transactions/restore"} {
		body := func(ids []string) object {
			if path == "/transactions/category" {
				return object{"ids": ids, "category": "lazer"}
			}
			return object{"ids": ids}
		}
		person.call(http.MethodPost, path, body(withUnknown), http.StatusNotFound)
		person.call(http.MethodPost, path, body([]string{}), http.StatusUnprocessableEntity)
		person.another().call(http.MethodPost, path, body(mine), http.StatusNotFound)
	}
	person.call(http.MethodPost, "/transactions/category", object{"ids": mine}, http.StatusUnprocessableEntity)
	require.Equal(t, before, person.month("2026-04"))

	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.call(http.MethodPost, "/transactions/delete", object{"ids": mine}, http.StatusConflict)
	person.call(http.MethodPost, "/transactions/category", object{"ids": mine, "category": "lazer"}, http.StatusConflict)
}
