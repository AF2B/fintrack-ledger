package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

func TestDeletedEntryComesBack(t *testing.T) {
	person := newPerson(t)
	purchase := entry("Notebook", "outro", "saida", 30000, today)
	purchase["installments"] = 3
	person.call(http.MethodPost, "/installment-plans", purchase, http.StatusCreated)
	before := person.month("2026-04")
	path := "/transactions/" + before.Transactions[0].ID

	person.call(http.MethodPost, path+"/restore", nil, http.StatusNotFound)
	person.call(http.MethodDelete, path, nil, http.StatusNoContent)
	require.Zero(t, person.month("2026-04").Count)
	person.another().call(http.MethodPost, path+"/restore", nil, http.StatusNotFound)

	person.call(http.MethodPost, path+"/restore", nil, http.StatusNoContent)
	require.Equal(t, before, person.month("2026-04"), "with its place in the plan")
	person.call(http.MethodPost, path+"/restore", nil, http.StatusNotFound)
}

func TestDeletedEntryDoesNotComeBack(t *testing.T) {
	recurring := entry("Internet", "contas", "saida", 100, today)
	delete(recurring, "date")
	recurring["day"] = 5
	tests := []struct {
		name   string
		happen func(person person)
		want   int
	}{
		{"to a closed month", func(person person) {
			person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
		}, http.StatusConflict},
		{"twice in the same month", func(person person) {
			person.call(http.MethodPost, "/recurring/apply?month=2026-04", nil, http.StatusOK)
		}, http.StatusConflict},
		{"after everything is erased", func(person person) {
			person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
		}, http.StatusNotFound},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			person := newPerson(t)
			person.call(http.MethodPost, "/recurring", recurring, http.StatusCreated)
			person.call(http.MethodPost, "/recurring/apply?month=2026-04", nil, http.StatusOK)
			path := "/transactions/" + person.month("2026-04").Transactions[0].ID
			person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
			person.call(http.MethodDelete, path, nil, http.StatusNoContent)

			test.happen(person)
			person.call(http.MethodPost, path+"/restore", nil, test.want)
		})
	}
}
