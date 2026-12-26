package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type forecastBody struct {
	Starting int `json:"starting_cents"`
	Months   []struct {
		Month   string
		Summary struct {
			Income  int `json:"income_cents"`
			Expense int `json:"expense_cents"`
		}
		Accumulated int `json:"accumulated_cents"`
	}
}

type upcomingBody struct {
	Days     int
	Expenses []struct {
		Description string
		Date        string
		Recorded    bool
	}
}

func (p person) forecast() forecastBody {
	p.t.Helper()
	return read[forecastBody](p.t, p.call(http.MethodGet, "/months/forecast", nil, http.StatusOK))
}

func TestForecastCountsWhatIsAlreadyKnown(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("Salário", "outro", "entrada", 100000, "2025-12-05"), http.StatusCreated)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 30000, 31), http.StatusCreated)
	purchase := entry("Notebook", "outro", "saida", 20000, today)
	purchase["installments"] = 2
	person.call(http.MethodPost, "/installment-plans", purchase, http.StatusCreated)

	before := person.forecast()

	require.Equal(t, 100000, before.Starting)
	accumulated := make(map[string]int, len(before.Months))
	for _, month := range before.Months {
		accumulated[month.Month] = month.Accumulated
	}
	require.Equal(t, map[string]int{
		"2026-04": 60000, "2026-05": 20000, "2026-06": -10000, "2026-07": -40000, "2026-08": -70000, "2026-09": -100000,
	}, accumulated)

	require.Equal(t, 1, person.apply("/recurring", "2026-04"))
	require.Equal(t, before, person.forecast(), "recording what was expected changes nothing")
	require.Zero(t, person.another().forecast().Months[0].Accumulated)
}

// An imported file is history: it is in the balance that the forecast starts from,
// whatever its days are.
func TestForecastStartsWithEveryImportedEntry(t *testing.T) {
	person := newPerson(t)
	person.upload(http.StatusNoContent, map[string][]byte{
		"banco.csv": []byte("Data;Descrição;Entrada;Saída\n31/03/2026;a;10,00;\n10/04/2026;b;1000,00;\n20/05/2026;c;;1,00\n"),
	})
	person.call(http.MethodPost, "/transactions", entry("d", "outro", "saida", 500, today), http.StatusCreated)

	forecast := person.forecast()

	require.Equal(t, 100900, forecast.Starting)
	require.Equal(t, 100400, forecast.Months[0].Accumulated)
}

// A person who deleted or changed the entry of the month did it on purpose.
func TestForecastDoesNotExpectAnAppliedEntryAgain(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Luz", 10000, 20), http.StatusCreated)
	person.apply("/recurring", "2026-04")
	path := "/transactions/" + person.month("2026-04").Transactions[0].ID
	person.call(http.MethodPut, path, entry("Luz", "moradia", "saida", 12345, "2026-04-20"), http.StatusNoContent)
	require.Equal(t, 12345, person.forecast().Months[0].Summary.Expense)

	person.call(http.MethodDelete, path, nil, http.StatusNoContent)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.call(http.MethodPost, "/recurring", recurringEntry("Água", 500, 20), http.StatusCreated)
	forecast := person.forecast()
	require.Equal(t, 1, forecast.Months[0].Summary.Expense, "a closed month receives nothing else")
	require.Equal(t, 10500, forecast.Months[1].Summary.Expense)
}

func TestForecastStartsWithTheMoneyOfTheAccounts(t *testing.T) {
	person := newPerson(t)
	person.createAccount("Banco", 50000)
	old := person.createAccount("Antiga", 700)
	person.createCard("Cartão", 25, 5)
	person.call(http.MethodPost, "/transactions", entryIn(old, "saida", 200, "2026-03-02"), http.StatusCreated)
	person.call(http.MethodDelete, "/accounts/"+old, nil, http.StatusNoContent)

	require.Equal(t, 50500, person.forecast().Starting)
}

func TestForecastExpectsARecurringEntryInTheMonthsThatWereSkipped(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 30000, 20), http.StatusCreated)
	before := person.forecast()

	person.apply("/recurring", "2026-07")

	require.Equal(t, before, person.forecast(), "the months in between are still to come")
	require.Equal(t, 1, person.apply("/recurring", "2026-05"))
	require.Equal(t, before, person.forecast())
}

func TestForecastWaitsForTheMonthThatARepeatedEntryStartsIn(t *testing.T) {
	person := newPerson(t)
	course := entry("Curso", "educacao", "saida", 30000, "2026-06-10")
	source := read[struct{ ID string }](t, person.call(http.MethodPost, "/transactions", course, http.StatusCreated))
	repeated := recurringEntry("Curso", 30000, 10)
	repeated["source"] = source.ID
	person.call(http.MethodPost, "/recurring", repeated, http.StatusCreated)

	expenses := make([]int, 0, 6)
	for _, month := range person.forecast().Months {
		expenses = append(expenses, month.Summary.Expense)
	}

	require.Equal(t, []int{0, 0, 30000, 30000, 30000, 30000}, expenses)
}

// A backup made before the months were kept only tells the last one.
func TestAnOldBackupStillTellsWhichMonthsWereApplied(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Luz", 10000, 20), http.StatusCreated)
	person.apply("/recurring", "2026-04")
	person.apply("/recurring", "2026-05")
	path := "/transactions/" + person.month("2026-04").Transactions[0].ID
	person.call(http.MethodPut, path, entry("Luz", "moradia", "saida", 12345, "2026-04-20"), http.StatusNoContent)
	before := person.forecast()
	backup := read[map[string]any](t, person.call(http.MethodGet, "/backup", nil, http.StatusOK))
	for _, item := range backup["recurring"].([]any) {
		delete(item.(map[string]any), "applied_months")
	}

	person.call(http.MethodPut, "/backup", backup, http.StatusNoContent)

	require.Equal(t, before, person.forecast())
}

// After everything is cleared, nothing was applied to the month anymore. What is in
// a closed month was, and stays.
func TestForecastExpectsARecurringEntryAgainAfterTheClearing(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 30000, 20), http.StatusCreated)
	person.apply("/recurring", "2026-03")
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)
	before := person.forecast()
	person.apply("/recurring", "2026-04")
	person.apply("/recurring", "2026-05")

	person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)

	require.Equal(t, before, person.forecast())
	require.Equal(t, 30000, person.forecast().Months[0].Summary.Expense)
	listed := read[[]recurringBody](t, person.call(http.MethodGet, "/recurring", nil, http.StatusOK))
	require.Equal(t, "2026-03", listed[0].LastMonth)
}

func TestUpcomingExpenses(t *testing.T) {
	person := newPerson(t)
	upcoming := func() upcomingBody {
		return read[upcomingBody](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	}
	require.NotNil(t, upcoming().Expenses, "an empty list, never null")

	person.call(http.MethodPost, "/recurring", recurringEntry("Luz", 10000, 20), http.StatusCreated)
	require.Equal(t, 7, upcoming().Days)
	require.Len(t, upcoming().Expenses, 1)
	require.False(t, upcoming().Expenses[0].Recorded)

	person.apply("/recurring", "2026-04")
	require.Len(t, upcoming().Expenses, 1)
	require.True(t, upcoming().Expenses[0].Recorded)
	require.Equal(t, "2026-04-20", upcoming().Expenses[0].Date)
}
