package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type plansBody struct {
	Plans []struct {
		ID             string
		PaidCount      int `json:"paid_count"`
		RemainingCount int `json:"remaining_count"`
	}
	Committed int `json:"committed_cents"`
}

func (p person) plans() plansBody {
	p.t.Helper()
	return read[plansBody](p.t, p.call(http.MethodGet, "/installment-plans", nil, http.StatusOK))
}

func (p person) createPlan(amount, installments int, date string) {
	p.t.Helper()
	body := entry("Notebook", "outro", "saida", amount, date)
	body["installments"] = installments
	p.call(http.MethodPost, "/installment-plans", body, http.StatusCreated)
}

func TestInstallmentPlanLifeCycle(t *testing.T) {
	person := newPerson(t)
	person.createPlan(10000, 3, "2026-04-10")
	require.Equal(t, 6667, person.plans().Committed)
	june := person.month("2026-06").Transactions[0]
	require.Equal(t, 3334, june.Amount)
	require.Equal(t, 3, june.Installment.Number)

	path := "/installment-plans/" + person.plans().Plans[0].ID
	person.another().call(http.MethodPost, path+"/settle", nil, http.StatusNotFound)

	person.call(http.MethodPost, path+"/anticipate", nil, http.StatusNoContent)
	require.Equal(t, 1, person.plans().Plans[0].RemainingCount)
	require.Equal(t, 2, person.month("2026-04").Count)

	person.call(http.MethodPost, path+"/settle", nil, http.StatusNoContent)
	require.Empty(t, person.plans().Plans)
	april := person.month("2026-04")
	require.Equal(t, 2, april.Count)
	require.Equal(t, -10000, april.Summary.Balance)
	require.Zero(t, person.month("2026-06").Count)
	person.call(http.MethodPost, path+"/settle", nil, http.StatusConflict)
}

func TestDeletePlan(t *testing.T) {
	person := newPerson(t)
	person.createPlan(10000, 2, "2026-04-10")
	path := "/installment-plans/" + person.plans().Plans[0].ID

	person.another().call(http.MethodDelete, path, nil, http.StatusNotFound)
	person.call(http.MethodDelete, path, nil, http.StatusNoContent)
	person.call(http.MethodDelete, path, nil, http.StatusNotFound)
	require.Zero(t, person.month("2026-04").Count)

	invalid := entry("x", "outro", "saida", 100, today)
	invalid["installments"] = 121
	person.call(http.MethodPost, "/installment-plans", invalid, http.StatusUnprocessableEntity)
}
