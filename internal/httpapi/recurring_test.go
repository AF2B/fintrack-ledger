package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"
)

type recurringBody struct {
	ID        string
	LastMonth string `json:"last_month"`
}

func recurringEntry(description string, amount, day int) object {
	return object{
		"description": description, "category": "moradia", "direction": "saida",
		"amount_cents": amount, "day": day, "note": "",
	}
}

func (p person) apply(path, month string) int {
	p.t.Helper()
	return read[struct{ Created int }](p.t, p.call(
		http.MethodPost, path+"/apply?month="+month, nil, http.StatusOK,
	)).Created
}

func TestRecurringEntriesAreAppliedOnce(t *testing.T) {
	person := newPerson(t)
	rent := read[recurringBody](t, person.call(
		http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 31), http.StatusCreated,
	))
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 31), http.StatusConflict)
	person.call(http.MethodPost, "/recurring", recurringEntry("Internet", 10000, 10), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("Internet", "moradia", "saida", 10000, "2026-04-10"), http.StatusCreated)

	require.Equal(t, 1, person.apply("/recurring/"+rent.ID, "2026-04"))
	require.Zero(t, person.apply("/recurring", "2026-04"))
	require.Equal(t, 2, person.month("2026-04").Count)
	require.Equal(t, "2026-04-30", person.month("2026-04").Transactions[1].Date)
	require.Equal(t, 2, person.apply("/recurring", "2026-05"))
	require.Zero(t, person.another().apply("/recurring", "2026-04"))

	listed := read[[]recurringBody](t, person.call(http.MethodGet, "/recurring", nil, http.StatusOK))
	require.Equal(t, "2026-05", listed[1].LastMonth)
}

func TestTheSameFeeRepeatsInTwoAccounts(t *testing.T) {
	person := newPerson(t)
	fee := recurringEntry("Tarifa", 1000, 5)
	fee["account"] = person.createAccount("Banco", 0)
	person.call(http.MethodPost, "/recurring", fee, http.StatusCreated)
	person.call(http.MethodPost, "/recurring", fee, http.StatusConflict)
	person.call(http.MethodPost, "/recurring", recurringEntry("Tarifa", 1000, 5), http.StatusConflict)
	fee["account"] = person.createAccount("Outro banco", 0)
	person.call(http.MethodPost, "/recurring", fee, http.StatusCreated)

	require.Equal(t, 2, person.apply("/recurring", "2026-04"))
	require.Zero(t, person.apply("/recurring", "2026-04"))
	require.Equal(t, map[string]int{"Banco": -1000, "Outro banco": -1000}, person.balances())
}

func TestEntryRepeatsFromItsMonthOn(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("Luz", "moradia", "saida", 12345, "2026-04-10"), http.StatusCreated)
	source := person.month("2026-04").Transactions[0].ID
	repeat := recurringEntry("Luz", 12000, 12)
	repeat["source"] = source

	person.another().call(http.MethodPost, "/recurring", repeat, http.StatusNotFound)
	created := read[recurringBody](t, person.call(http.MethodPost, "/recurring", repeat, http.StatusCreated))
	require.Equal(t, "2026-04", created.LastMonth)
	require.Zero(t, person.apply("/recurring", "2026-04"), "the month already has it, with another amount")
	require.Zero(t, person.apply("/recurring", "2026-03"), "it had not started")
	require.Equal(t, 1, person.apply("/recurring", "2026-05"))

	repeat["amount_cents"] = 1
	person.call(http.MethodPost, "/recurring", repeat, http.StatusConflict)
	person.call(http.MethodDelete, "/recurring/"+created.ID, nil, http.StatusNoContent)
	person.call(http.MethodPost, "/recurring", repeat, http.StatusCreated)
	require.Len(t, read[[]recurringBody](t, person.call(http.MethodGet, "/recurring", nil, http.StatusOK)), 1)
}

func TestHistoryDoesNotRepeat(t *testing.T) {
	person := newPerson(t)
	file := []byte("Data;Descrição;Valor\n10/04/2026;Luz;-10,00\n")
	person.upload(http.StatusNoContent, map[string][]byte{"antigo.csv": file})
	archived := read[[]struct{ ID string }](t, person.call(http.MethodGet, "/archives/transactions", nil, http.StatusOK))
	repeat := recurringEntry("Luz", 1000, 10)
	repeat["source"] = archived[0].ID

	person.call(http.MethodPost, "/recurring", repeat, http.StatusConflict)

	delete(repeat, "source")
	person.call(http.MethodPost, "/recurring", repeat, http.StatusCreated)
	require.Equal(t, 1, person.apply("/recurring", "2026-04"))
	require.Equal(t, 1, person.month("2026-04").Count)
}

func TestRecurringIgnoresEntriesThatOnlyLookAlike(t *testing.T) {
	person := newPerson(t)
	transfer := recurringEntry("Transferência", 10000, 10)
	person.call(http.MethodPost, "/recurring", transfer, http.StatusCreated)
	transfer["direction"] = "entrada"
	person.call(http.MethodPost, "/recurring", transfer, http.StatusCreated)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 5), http.StatusCreated)

	// The month has the same rent only in an imported file, which is history.
	person.call(http.MethodPost, "/transactions", entry("Aluguel", "moradia", "saida", 150000, "2026-04-05"), http.StatusCreated)
	file := person.call(http.MethodGet, "/months/2026-04/export", nil, http.StatusOK)
	person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
	person.upload(http.StatusNoContent, map[string][]byte{"antigo.xlsx": file})

	require.Equal(t, 3, person.apply("/recurring", "2026-04"))
	require.Zero(t, person.apply("/recurring", "2026-04"))
	require.Equal(t, 3, person.month("2026-04").Count)
}

func TestChangeAndDeleteRecurring(t *testing.T) {
	person := newPerson(t)
	created := read[recurringBody](t, person.call(
		http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 5), http.StatusCreated,
	))
	path := "/recurring/" + created.ID
	person.apply("/recurring", "2026-04")

	person.call(http.MethodPut, path, recurringEntry("Aluguel", 160000, 5), http.StatusNoContent)
	person.call(http.MethodPut, path, recurringEntry("Aluguel", 160000, 0), http.StatusUnprocessableEntity)
	require.Zero(t, person.apply("/recurring", "2026-04"))
	require.Equal(t, 150000, person.month("2026-04").Transactions[0].Amount)

	person.another().call(http.MethodDelete, path, nil, http.StatusNotFound)
	person.call(http.MethodDelete, path, nil, http.StatusNoContent)
	person.call(http.MethodPost, path+"/apply?month=2026-04", nil, http.StatusNotFound)
	require.Equal(t, 1, person.month("2026-04").Count)
}

func TestRecurringCannotBecomeEqualToAnother(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 5), http.StatusCreated)
	other := read[recurringBody](t, person.call(
		http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 6), http.StatusCreated,
	))
	path := "/recurring/" + other.ID

	person.call(http.MethodPut, path, recurringEntry("Aluguel", 150000, 5), http.StatusConflict)
	person.call(http.MethodPut, path, recurringEntry("Aluguel", 150000, 6), http.StatusNoContent)
	person.another().call(http.MethodPut, path, recurringEntry("Aluguel", 150000, 6), http.StatusNotFound)
}

func TestRecurringSummaryIsOfTheOwner(t *testing.T) {
	type summary struct {
		Expense int `json:"expense_cents"`
	}
	person := newPerson(t)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 1500, 10), http.StatusCreated)

	mine := read[summary](t, person.call(http.MethodGet, "/recurring/summary", nil, http.StatusOK))
	theirs := read[summary](t, person.another().call(http.MethodGet, "/recurring/summary", nil, http.StatusOK))

	require.Equal(t, 1500, mine.Expense)
	require.Zero(t, theirs.Expense)
}
