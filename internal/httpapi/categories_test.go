package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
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
	require.Len(t, person.categories(), len(category.Builtins()))
	violin := person.createCategory("Violão")

	person.call(http.MethodPost, "/categories", object{"label": "violão"}, http.StatusConflict)
	person.call(http.MethodPost, "/categories", object{"label": "Lazer"}, http.StatusConflict)
	person.call(http.MethodPost, "/categories", object{"label": " "}, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transactions", entry("Cordas", violin, "saida", 1, today), http.StatusCreated)
	person.another().call(http.MethodPost, "/transactions", entry("x", violin, "saida", 1, today), http.StatusUnprocessableEntity)

	person.call(http.MethodDelete, "/categories/moradia", nil, http.StatusNotFound)
	person.call(http.MethodDelete, "/categories/"+violin, nil, http.StatusNoContent)
	person.call(http.MethodDelete, "/categories/"+violin, nil, http.StatusNotFound)

	all := person.categories()
	require.Equal(t, categoryBody{ID: violin, Label: "Violão", Removed: true}, all[len(all)-1])
	require.Equal(t, 1, person.month("2026-04").Count)
	require.NotEqual(t, violin, person.createCategory("Violão"))
}
