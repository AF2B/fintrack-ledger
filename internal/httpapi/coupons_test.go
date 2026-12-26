package httpapi_test

import (
	"encoding/json"
	"net/http"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"
)

const couponTotal = 100 // the amount of purchase()

func couponOf(id string) string { return "/transactions/" + id + "/coupon" }

// coffee is a coupon with a single item.
func coffee(keyDigit, day string, price int) object {
	return object{
		"access_key": strings.Repeat(keyDigit, 44), "store": "Mercado Azul", "date": day, "total_cents": couponTotal,
		"items": []object{{
			"description": "Café 500g", "code": "1", "quantity_e4": 10_000, "unit": "UN",
			"unit_price_cents": price, "total_cents": price,
		}},
	}
}

type couponMatch struct {
	Recorded *struct{ ID string }
	Similar  []struct{ ID string }
}

func (p person) match(keyDigit, day string) couponMatch {
	p.t.Helper()
	path := "/transactions/coupon-matches?total_cents=100&date=" + day + "&key=" + strings.Repeat(keyDigit, 44)
	return read[couponMatch](p.t, p.call(http.MethodGet, path, nil, http.StatusOK))
}

func TestCouponFollowsItsEntry(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	content := coffee("1", today, couponTotal)
	person.call(http.MethodGet, couponOf(id), nil, http.StatusNotFound)

	person.call(http.MethodPut, couponOf(id), content, http.StatusNoContent)
	person.call(http.MethodPut, couponOf(id), content, http.StatusNoContent)
	want, err := json.Marshal(content)
	require.NoError(t, err)
	require.JSONEq(t, string(want), string(person.call(http.MethodGet, couponOf(id), nil, http.StatusOK)))
	person.another().call(http.MethodGet, couponOf(id), nil, http.StatusNotFound)
	person.another().call(http.MethodPut, couponOf(id), content, http.StatusNotFound)

	other := person.purchase()
	person.call(http.MethodPut, couponOf(other), content, http.StatusConflict)
	person.call(http.MethodDelete, "/transactions/"+id, nil, http.StatusNoContent)
	person.call(http.MethodGet, couponOf(id), nil, http.StatusNotFound)
	person.call(http.MethodPost, "/transactions/"+id+"/restore", nil, http.StatusNoContent)
	person.call(http.MethodGet, couponOf(id), nil, http.StatusOK)

	person.call(http.MethodDelete, "/transactions/"+id, nil, http.StatusNoContent)
	person.call(http.MethodPut, couponOf(other), content, http.StatusNoContent)

	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.call(http.MethodPut, couponOf(other), content, http.StatusConflict)
	person.call(http.MethodDelete, couponOf(other), nil, http.StatusConflict)
	person.call(http.MethodPost, "/months/2026-04/reopen", nil, http.StatusNoContent)
	person.call(http.MethodDelete, couponOf(other), nil, http.StatusNoContent)
	person.call(http.MethodGet, couponOf(other), nil, http.StatusNotFound)
}

func TestRefusedCoupon(t *testing.T) {
	person := newPerson(t)
	content := coffee("1", today, couponTotal)
	content["items"] = []object{}
	person.call(http.MethodPut, couponOf(person.purchase()), content, http.StatusUnprocessableEntity)
	person.call(http.MethodGet, "/transactions/coupon-matches?total_cents=x&date=x", nil, http.StatusBadRequest)
	person.call(http.MethodGet, "/transactions/coupon-matches?total_cents=1&date=2026-04-15&key=%00", nil, http.StatusBadRequest)
}

func TestCouponFindsItsEntry(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	person.call(http.MethodPost, "/transactions", entry("Salário", "outro", "entrada", couponTotal, today), http.StatusCreated)

	found := person.match("1", "2026-04-13")
	require.Nil(t, found.Recorded)
	require.Len(t, found.Similar, 1, "income is never a purchase")
	require.Equal(t, id, found.Similar[0].ID)
	require.Empty(t, person.match("1", "2026-05-13").Similar)

	person.call(http.MethodPut, couponOf(id), coffee("1", today, couponTotal), http.StatusNoContent)
	found = person.match("1", today)
	require.Equal(t, id, found.Recorded.ID)
	require.Empty(t, person.match("2", today).Similar, "it already has a coupon")
}

func TestPricesAndBackupOfCoupons(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPut, couponOf(person.purchase()), coffee("1", "2026-03-01", 2000), http.StatusNoContent)
	person.call(http.MethodPut, couponOf(person.purchase()), coffee("2", today, 2600), http.StatusNoContent)
	person.call(http.MethodPut, couponOf(person.purchase()), coffee("3", "2024-03-01", 1), http.StatusNoContent)
	deleted := person.purchase()
	person.call(http.MethodPut, couponOf(deleted), coffee("4", "2026-02-01", 1), http.StatusNoContent)
	person.call(http.MethodDelete, "/transactions/"+deleted, nil, http.StatusNoContent)

	prices := person.call(http.MethodGet, "/transactions/prices", nil, http.StatusOK)
	require.JSONEq(t, `{"count":1,"before_cents":2000,"now_cents":2600,"change_bp":3000}`,
		string(read[map[string]json.RawMessage](t, prices)["basket"]))

	backup := person.call(http.MethodGet, "/backup", nil, http.StatusOK)
	other := person.another()
	other.call(http.MethodPut, "/backup", json.RawMessage(backup), http.StatusNoContent)
	require.JSONEq(t, string(backup), string(other.call(http.MethodGet, "/backup", nil, http.StatusOK)))
	require.JSONEq(t, string(prices), string(other.call(http.MethodGet, "/transactions/prices", nil, http.StatusOK)))
}
