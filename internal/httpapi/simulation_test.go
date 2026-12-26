package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type outlookBody struct {
	forecastBody

	Average  int    `json:"average_cents"`
	Negative string `json:"negative_month"`
}

type simulationBody struct {
	Living  int `json:"living_cents"`
	Current outlookBody
	Changed outlookBody
	Cards   []struct {
		Name    string
		DueOn   string `json:"due_on"`
		Current int    `json:"current_cents"`
		Changed int    `json:"changed_cents"`
	}
}

func (p person) simulate(scenario map[string]any) simulationBody {
	p.t.Helper()
	return read[simulationBody](p.t, p.call(http.MethodPost, "/months/simulation", scenario, http.StatusOK))
}

func TestSimulationComparesAndRecordsNothing(t *testing.T) {
	person := newPerson(t)
	card := person.createCard("Cartão", 25, 5)
	person.call(http.MethodPost, "/transactions", entry("Mercado", "mercado", "saida", 30000, "2026-03-05"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("Mercado", "mercado", "saida", 10000, today), http.StatusCreated)
	person.createPlan(30000, 3, "2026-02-10")
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 5000, 5), http.StatusCreated)
	person.apply("/recurring", "2026-03")
	before := person.call(http.MethodGet, "/backup", nil, http.StatusOK)

	simulation := person.simulate(map[string]any{
		"months":    3,
		"purchases": []any{map[string]any{"amount_cents": 60000, "installments": 2, "date": today, "account": card}},
	})

	require.Equal(t, 30000, simulation.Living, "without the plan and the recurring entry")
	require.Equal(t, 10000+10000+20000+5000, simulation.Current.Months[0].Summary.Expense)
	require.Equal(t, 30000+5000, simulation.Current.Months[1].Summary.Expense)
	require.Equal(t, 65000, simulation.Changed.Months[1].Summary.Expense)
	require.Equal(t, "2026-04", simulation.Changed.Negative)
	require.Len(t, simulation.Cards, 2)
	require.Equal(t, 30000, simulation.Cards[0].Changed)
	require.JSONEq(t, string(before), string(person.call(http.MethodGet, "/backup", nil, http.StatusOK)))
}

func TestSimulationRefusesWhatItDoesNotKnow(t *testing.T) {
	person := newPerson(t)
	unknown := "01a2a7c3-347e-7a42-9fc8-8a14e124e088"
	tests := []struct {
		name     string
		scenario map[string]any
		want     int
	}{
		{"no months", map[string]any{}, http.StatusUnprocessableEntity},
		{"another field", map[string]any{"months": 1, "x": 1}, http.StatusBadRequest},
		{"recurring entry", map[string]any{
			"months": 1, "recurring": []any{map[string]any{"id": unknown, "amount_cents": 0, "from": "2026-05"}},
		}, http.StatusUnprocessableEntity},
		{"plan", map[string]any{
			"months": 6, "settlements": []any{map[string]any{"plan_id": unknown, "amount_cents": 1}},
		}, http.StatusUnprocessableEntity},
	}
	for _, test := range tests {
		t.Run(test.name, func(*testing.T) {
			person.call(http.MethodPost, "/months/simulation", test.scenario, test.want)
		})
	}
}
