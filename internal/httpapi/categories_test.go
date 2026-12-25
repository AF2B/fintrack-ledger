package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type categoryBody struct {
	ID      string
	Label   string
	Removed bool
}

func (p person) categories() []categoryBody {
	p.t.Helper()
	return read[[]categoryBody](p.t, p.call(http.MethodGet, "/categories", nil, http.StatusOK))
}

func (p person) createCategory(label string) string {
	p.t.Helper()
	return read[categoryBody](p.t, p.call(
		http.MethodPost, "/categories", object{"label": label, "icon": ""}, http.StatusCreated,
	)).ID
}

func TestCustomCategories(t *testing.T) {
	person := newPerson(t)
	require.Len(t, person.categories(), 8)
	pets := person.createCategory("Pets")

	person.call(http.MethodPost, "/categories", object{"label": "pets"}, http.StatusConflict)
	person.call(http.MethodPost, "/categories", object{"label": "Lazer"}, http.StatusConflict)
	person.call(http.MethodPost, "/categories", object{"label": " "}, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transactions", entry("Ração", pets, "saida", 1, today), http.StatusCreated)
	person.another().call(http.MethodPost, "/transactions", entry("x", pets, "saida", 1, today), http.StatusUnprocessableEntity)

	person.call(http.MethodDelete, "/categories/moradia", nil, http.StatusNotFound)
	person.call(http.MethodDelete, "/categories/"+pets, nil, http.StatusNoContent)
	person.call(http.MethodDelete, "/categories/"+pets, nil, http.StatusNotFound)

	all := person.categories()
	require.Equal(t, categoryBody{ID: pets, Label: "Pets", Removed: true}, all[8])
	require.Equal(t, 1, person.month("2026-04").Count)
	require.NotEqual(t, pets, person.createCategory("Pets"))
}
