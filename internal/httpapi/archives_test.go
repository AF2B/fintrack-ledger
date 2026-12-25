package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type historyBody struct {
	Archives []struct {
		ID      string
		Name    string
		Origin  string
		Count   int
		Summary struct {
			Balance int `json:"balance_cents"`
		}
	}
	Months []struct {
		Month       string
		Accumulated int `json:"accumulated_cents"`
	}
}

func (p person) history() historyBody {
	p.t.Helper()
	return read[historyBody](p.t, p.call(http.MethodGet, "/archives", nil, http.StatusOK))
}

func TestClosedMonthNeverChanges(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusConflict)
	person.call(http.MethodPost, "/transactions", entry("Salário", "outro", "entrada", 5000, "2026-04-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("Maio", "outro", "saida", 1, "2026-05-01"), http.StatusCreated)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 1, 5), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)

	april := person.month("2026-04")
	require.True(t, april.Closed)
	require.Equal(t, 1, april.Count)
	salary := "/transactions/" + april.Transactions[0].ID
	may := "/transactions/" + person.month("2026-05").Transactions[0].ID

	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusConflict)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusConflict)
	person.call(http.MethodPut, salary, entry("x", "outro", "saida", 1, "2026-05-01"), http.StatusConflict)
	person.call(http.MethodPut, may, entry("x", "outro", "saida", 1, today), http.StatusConflict)
	person.call(http.MethodDelete, salary, nil, http.StatusConflict)
	person.call(http.MethodPost, "/recurring/apply?month=2026-04", nil, http.StatusConflict)
	plan := entry("x", "outro", "saida", 100, "2026-03-10")
	plan["installments"] = 3
	person.call(http.MethodPost, "/installment-plans", plan, http.StatusConflict)
	person.call(http.MethodDelete, "/archives/"+person.history().Archives[0].ID, nil, http.StatusConflict)

	person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
	require.Equal(t, 1, person.month("2026-04").Count)
	require.Zero(t, person.month("2026-05").Count)

	person.call(http.MethodPost, "/months/2026-04/reopen", nil, http.StatusNoContent)
	person.call(http.MethodPost, "/months/2026-04/reopen", nil, http.StatusNotFound)
	require.False(t, person.month("2026-04").Closed)
	person.call(http.MethodDelete, salary, nil, http.StatusNoContent)
}

func TestPlanAcrossAClosedMonth(t *testing.T) {
	person := newPerson(t)
	person.createPlan(30000, 3, "2026-03-10")
	path := "/installment-plans/" + person.plans().Plans[0].ID
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)

	require.Equal(t, 2, person.plans().Plans[0].PaidCount)
	person.call(http.MethodPost, path+"/settle", nil, http.StatusConflict)
	person.call(http.MethodPost, path+"/anticipate", nil, http.StatusConflict)
	person.call(http.MethodDelete, path, nil, http.StatusNoContent)
	require.Equal(t, 1, person.month("2026-04").Count)
	require.Zero(t, person.month("2026-05").Count)
}

func TestHistoryComparesClosedMonths(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("a", "outro", "entrada", 5000, "2026-03-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("b", "outro", "saida", 2000, "2026-04-01"), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)

	history := person.history()
	require.Equal(t, "2026-03.xlsx", history.Archives[0].Name)
	require.Equal(t, "fechamento", history.Archives[0].Origin)
	require.Equal(t, 5000, history.Archives[0].Summary.Balance)
	require.Equal(t, 3000, history.Months[1].Accumulated)
	require.Empty(t, person.another().history().Archives)

	person.call(http.MethodDelete, "/archives", nil, http.StatusNoContent)
	require.Empty(t, person.history().Archives)
	require.Zero(t, person.month("2026-04").Count)
}
