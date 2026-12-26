package httpapi_test

import (
	"net/http"
	"net/url"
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

func TestCategorySuggestion(t *testing.T) {
	type suggestion struct{ Category, Direction *string }
	person := newPerson(t)
	suggest := func(description string) suggestion {
		path := "/categories/suggestion?" + url.Values{"description": {description}}.Encode()
		return read[suggestion](t, person.call(http.MethodGet, path, nil, http.StatusOK))
	}

	ride := suggest("Uber centro")
	require.Equal(t, "transporte", *ride.Category)
	require.Equal(t, "saida", *ride.Direction)
	pay := suggest("Salário")
	require.Equal(t, "salario", *pay.Category)
	require.Equal(t, "entrada", *pay.Direction)
	require.Equal(t, suggestion{}, suggest("Zzz"))
	require.Equal(t, suggestion{}, suggest(""))

	person.call(http.MethodPost, "/transactions", entry("Zzz 12", "lazer", "saida", 1, today), http.StatusCreated)
	require.Equal(t, "lazer", *suggest("zzz 99").Category)
	path := "/categories/suggestion?description=zzz"
	other := read[suggestion](t, person.another().call(http.MethodGet, path, nil, http.StatusOK))
	require.Nil(t, other.Category, "what a person did is only theirs")
}
