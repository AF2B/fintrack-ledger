package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"
)

const tomorrow = "2026-04-16"

type accountBody struct {
	ID      string
	Name    string
	Removed bool
	Balance int `json:"balance_cents"`
}

func (p person) createAccount(name string, initial int) string {
	p.t.Helper()
	return read[accountBody](p.t, p.call(
		http.MethodPost, "/accounts", object{"name": name, "initial_cents": initial}, http.StatusCreated,
	)).ID
}

func (p person) balances() map[string]int {
	p.t.Helper()
	accounts := read[[]accountBody](p.t, p.call(http.MethodGet, "/accounts", nil, http.StatusOK))
	balances := make(map[string]int, len(accounts))
	for _, account := range accounts {
		balances[account.Name] = account.Balance
	}
	return balances
}

func entryIn(account, direction string, amount int, date string) object {
	content := entry("x", "outro", direction, amount, date)
	content["account"] = account
	return content
}

func transfer(from, to string, amount int, date string) object {
	return object{"from": from, "to": to, "amount_cents": amount, "date": date, "note": ""}
}

func TestAccountsHoldTheirOwnBalance(t *testing.T) {
	person := newPerson(t)
	bank := person.createAccount(" Banco ", 100000)
	wallet := person.createAccount("Carteira", -500)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "entrada", 5000, today), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "saida", 2000, today), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "saida", 70000, tomorrow), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 9, today), http.StatusCreated)
	require.Equal(t, map[string]int{"Banco": 103000, "Carteira": -500}, person.balances())

	summary := person.month("2026-04").Summary
	person.call(http.MethodPost, "/transfers", transfer(bank, wallet, 3000, today), http.StatusNoContent)
	person.call(http.MethodPost, "/transfers", transfer(bank, wallet, 1, tomorrow), http.StatusNoContent)
	require.Equal(t, map[string]int{"Banco": 100000, "Carteira": 2500}, person.balances())
	require.Equal(t, summary, person.month("2026-04").Summary)
	require.Len(t, person.month("2026-04&account="+bank).Transactions, 3)
	loose := person.month("2026-04&account=none").Transactions
	require.Len(t, loose, 1)
	require.Equal(t, "x", loose[0].Description)
	person.call(http.MethodGet, "/transactions?month=2026-04&account=x", nil, http.StatusBadRequest)
	require.Empty(t, person.another().balances())

	latest := read[[]struct{ ID, Date string }](t, person.call(http.MethodGet, "/transfers", nil, http.StatusOK))
	require.Equal(t, tomorrow, latest[0].Date)
	person.another().call(http.MethodDelete, "/transfers/"+latest[1].ID, nil, http.StatusNotFound)
	person.call(http.MethodDelete, "/transfers/"+latest[1].ID, nil, http.StatusNoContent)
	require.Equal(t, map[string]int{"Banco": 103000, "Carteira": -500}, person.balances())
}

func TestAccountsAreNamedOnce(t *testing.T) {
	person := newPerson(t)
	bank := person.createAccount("Banco", 0)
	person.createAccount("Carteira", 0)
	same := object{"name": "BANCO", "initial_cents": 0}
	person.call(http.MethodPost, "/accounts", same, http.StatusConflict)
	person.call(http.MethodPut, "/accounts/"+bank, object{"name": "carteira", "initial_cents": 0}, http.StatusConflict)
	person.call(http.MethodPut, "/accounts/"+bank, object{"name": "", "initial_cents": 0}, http.StatusUnprocessableEntity)
	person.call(http.MethodPut, "/accounts/"+bank, object{"name": "Banco novo", "initial_cents": 7}, http.StatusNoContent)
	person.another().call(http.MethodPut, "/accounts/"+bank, same, http.StatusNotFound)
	require.Equal(t, map[string]int{"Banco novo": 7, "Carteira": 0}, person.balances())

	person.call(http.MethodPost, "/transactions", entryIn(bank, "entrada", 1, today), http.StatusCreated)
	person.call(http.MethodDelete, "/accounts/"+bank, nil, http.StatusNoContent)
	person.call(http.MethodDelete, "/accounts/"+bank, nil, http.StatusNotFound)
	require.Equal(t, 8, person.balances()["Banco novo"])
	person.createAccount("Banco novo", 0)
}

func TestAnAccountFollowsTheEntry(t *testing.T) {
	person := newPerson(t)
	bank := person.createAccount("Banco", 0)
	rent := recurringEntry("Aluguel", 1000, 1)
	rent["account"] = bank
	person.call(http.MethodPost, "/recurring", rent, http.StatusCreated)
	person.apply("/recurring", "2026-04")
	plan := entryIn(bank, "saida", 300, today)
	plan["installments"] = 3
	person.call(http.MethodPost, "/installment-plans", plan, http.StatusCreated)
	batch := object{"entries": []object{entryIn(bank, "entrada", 50, today)}}
	person.call(http.MethodPost, "/transactions/batch", batch, http.StatusNoContent)
	require.Equal(t, -1050, person.balances()["Banco"])

	ids := person.ids()
	person.call(http.MethodPost, "/transactions/delete", object{"ids": ids}, http.StatusNoContent)
	require.Zero(t, person.balances()["Banco"])
	person.call(http.MethodPost, "/transactions/restore", object{"ids": ids}, http.StatusNoContent)
	require.Equal(t, -1050, person.balances()["Banco"])

	person.call(http.MethodPost, "/transactions/account", object{"ids": ids}, http.StatusNoContent)
	require.Zero(t, person.balances()["Banco"])
	person.call(http.MethodPost, "/transactions/account", object{"ids": ids, "account": bank}, http.StatusNoContent)
	require.Equal(t, -1050, person.balances()["Banco"])
}

func TestAccountsOfSomeoneElseAreRefused(t *testing.T) {
	person := newPerson(t)
	mine := person.createAccount("Banco", 0)
	theirs := person.another().createAccount("Banco", 0)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)

	person.call(http.MethodPost, "/transactions", entryIn(theirs, "saida", 1, today), http.StatusUnprocessableEntity)
	rent := recurringEntry("Aluguel", 1, 1)
	rent["account"] = theirs
	person.call(http.MethodPost, "/recurring", rent, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transactions/batch", object{"entries": []object{entryIn(theirs, "saida", 1, today)}}, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transactions/account", object{"ids": person.ids(), "account": theirs}, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transfers", transfer(mine, theirs, 1, today), http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/transfers", transfer(mine, mine, 1, today), http.StatusUnprocessableEntity)
	require.Equal(t, 1, person.month("2026-04").Count)
	require.JSONEq(t, "[]", string(person.call(http.MethodGet, "/transfers", nil, http.StatusOK)))
}

func TestATransferIsSentOnceAndRespectsAClosedMonth(t *testing.T) {
	person := newPerson(t)
	bank, wallet := person.createAccount("Banco", 0), person.createAccount("Carteira", 0)
	key := uuid.NewString()
	person.callOnce(http.MethodPost, "/transfers", key, transfer(bank, wallet, 5, today), http.StatusNoContent)
	person.callOnce(http.MethodPost, "/transfers", key, transfer(bank, wallet, 6, today), http.StatusConflict)

	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.callOnce(http.MethodPost, "/transfers", key, transfer(bank, wallet, 5, today), http.StatusNoContent)
	person.call(http.MethodPost, "/transfers", transfer(bank, wallet, 5, today), http.StatusConflict)
	id := read[[]struct{ ID string }](t, person.call(http.MethodGet, "/transfers", nil, http.StatusOK))[0].ID
	person.call(http.MethodDelete, "/transfers/"+id, nil, http.StatusConflict)
	require.Equal(t, map[string]int{"Banco": -5, "Carteira": 5}, person.balances())
}

func (p person) createCard(name string, closingDay, dueDay int) string {
	p.t.Helper()
	card := object{"closing_day": closingDay, "due_day": dueDay}
	return read[accountBody](p.t, p.call(
		http.MethodPost, "/accounts", object{"name": name, "initial_cents": 0, "card": card}, http.StatusCreated,
	)).ID
}

func TestACardHasStatements(t *testing.T) {
	person := newPerson(t)
	card, bank := person.createCard("Cartão", 10, 17), person.createAccount("Banco", 0)
	plan := entryIn(card, "saida", 900, "2026-04-09")
	plan["installments"] = 3
	person.call(http.MethodPost, "/installment-plans", plan, http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 50, "2026-04-10"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "saida", 7, today), http.StatusCreated)

	plans := read[struct{ Plans []struct{ Account string } }](t, person.call(http.MethodGet, "/installment-plans", nil, http.StatusOK))
	require.Equal(t, card, plans.Plans[0].Account)

	path := "/accounts/" + card + "/statements"
	statements := read[[]struct {
		ClosesOn string `json:"closes_on"`
		DueOn    string `json:"due_on"`
		Amount   int    `json:"amount_cents"`
		Closed   bool
	}](t, person.call(http.MethodGet, path, nil, http.StatusOK))
	amounts := make([]int, len(statements))
	for index, statement := range statements {
		amounts[index] = statement.Amount
	}
	require.Equal(t, []int{0, 300, 350, 300, 0, 0}, amounts)
	require.True(t, statements[1].Closed)
	require.Equal(t, "2026-05-10", statements[2].ClosesOn)
	require.Equal(t, "2026-05-17", statements[2].DueOn)
	inside := read[monthBody](t, person.call(http.MethodGet, path+"/2026-05-10", nil, http.StatusOK))
	require.Equal(t, 2, inside.Count)
	require.Equal(t, -350, inside.Summary.Balance)
	person.call(http.MethodGet, path+"/2026-05-11", nil, http.StatusNotFound)
	person.call(http.MethodGet, path+"/x", nil, http.StatusNotFound)
	person.call(http.MethodGet, "/accounts/"+bank+"/statements/2026-05-10", nil, http.StatusNotFound)
	person.another().call(http.MethodGet, path+"/2026-05-10", nil, http.StatusNotFound)

	payment := object{"from": bank, "to": card, "amount_cents": 120, "date": today}
	person.call(http.MethodPost, "/transfers", payment, http.StatusNoContent)
	remaining := read[[]struct {
		Cents int `json:"remaining_cents"`
	}](t, person.call(http.MethodGet, path, nil, http.StatusOK))
	require.Equal(t, 180, remaining[1].Cents)

	require.JSONEq(t, "[]", string(person.call(http.MethodGet, "/accounts/"+bank+"/statements", nil, http.StatusOK)))
	person.another().call(http.MethodGet, path, nil, http.StatusNotFound)
	wrong := object{"name": "x", "initial_cents": 0, "card": object{"closing_day": 32, "due_day": 0}}
	person.call(http.MethodPost, "/accounts", wrong, http.StatusUnprocessableEntity)
	person.call(http.MethodPut, "/accounts/"+card, object{"name": "Conta", "initial_cents": 0}, http.StatusNoContent)
	require.JSONEq(t, "[]", string(person.call(http.MethodGet, path, nil, http.StatusOK)))
}

func TestAPersonPaysTheStatementAndNotThePurchases(t *testing.T) {
	type upcoming struct {
		Expenses   []struct{ Description string }
		Statements []struct {
			Account   string
			Name      string
			DueOn     string `json:"due_on"`
			Remaining int    `json:"remaining_cents"`
		}
	}
	person := newPerson(t)
	card, bank := person.createCard("Cartão", 10, 17), person.createAccount("Banco", 0)
	person.createCard("Vence depois", 10, 28)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 300, "2026-04-05"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 50, "2026-04-16"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "saida", 7, "2026-04-16"), http.StatusCreated)

	next := read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Len(t, next.Expenses, 1, "only the one of the bank")
	require.Len(t, next.Statements, 1)
	require.Equal(t, card, next.Statements[0].Account)
	require.Equal(t, "Cartão", next.Statements[0].Name)
	require.Equal(t, "2026-04-17", next.Statements[0].DueOn)
	require.Equal(t, 300, next.Statements[0].Remaining)

	person.call(http.MethodPost, "/transfers", transfer(bank, card, 300, today), http.StatusNoContent)
	next = read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Empty(t, next.Statements, "already paid")
}

func TestAnOverdueStatementStaysUntilItIsPaid(t *testing.T) {
	type upcoming struct {
		Expenses   []struct{ Description string }
		Statements []struct {
			DueOn   string `json:"due_on"`
			Overdue bool
		}
	}
	person := newPerson(t)
	card, bank := person.createCard("Cartão", 5, 12), person.createAccount("Banco", 0)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 300, "2026-04-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 50, "2026-04-17"), http.StatusCreated)

	next := read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Len(t, next.Statements, 1)
	require.Equal(t, "2026-04-12", next.Statements[0].DueOn)
	require.True(t, next.Statements[0].Overdue)
	require.Empty(t, next.Expenses)

	person.call(http.MethodPost, "/transfers", transfer(bank, card, 300, today), http.StatusNoContent)
	next = read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Empty(t, next.Statements)

	person.call(http.MethodDelete, "/accounts/"+card, nil, http.StatusNoContent)
	next = read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Len(t, next.Expenses, 1, "nobody pays the statement of a removed card")
}

func TestAScheduledPaymentIsNotAskedForAgain(t *testing.T) {
	type statement struct {
		Remaining int `json:"remaining_cents"`
		Scheduled int `json:"scheduled_cents"`
	}
	person := newPerson(t)
	card, bank := person.createCard("Cartão", 10, 17), person.createAccount("Banco", 1000)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 300, "2026-04-05"), http.StatusCreated)
	person.call(http.MethodPost, "/transfers", transfer(bank, card, 200, tomorrow), http.StatusNoContent)
	person.call(http.MethodPost, "/transfers", transfer(card, bank, 70, tomorrow), http.StatusNoContent)

	statements := read[[]statement](t, person.call(http.MethodGet, "/accounts/"+card+"/statements", nil, http.StatusOK))
	require.Equal(t, statement{Remaining: 100, Scheduled: 200}, statements[1])
	require.Equal(t, map[string]int{"Banco": 1000, "Cartão": -300}, person.balances(), "nothing has moved yet")

	person.call(http.MethodPost, "/transfers", transfer(bank, card, 100, tomorrow), http.StatusNoContent)
	next := read[struct{ Statements []object }](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Empty(t, next.Statements)
}

func TestWhatIsOwedFromBeforeTheListIsStillAskedFor(t *testing.T) {
	type statement struct {
		Amount    int `json:"amount_cents"`
		Remaining int `json:"remaining_cents"`
		Carried   int `json:"carried_cents"`
		Payable   int `json:"payable_cents"`
	}
	type upcoming struct {
		Statements []struct {
			DueOn     string `json:"due_on"`
			Remaining int    `json:"remaining_cents"`
		}
	}
	person := newPerson(t)
	card, bank := person.createCard("Cartão", 10, 17), person.createAccount("Banco", 1000)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 70, "2026-01-05"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 300, "2026-04-05"), http.StatusCreated)

	statements := read[[]statement](t, person.call(http.MethodGet, "/accounts/"+card+"/statements", nil, http.StatusOK))
	require.Equal(t, []statement{{Carried: 70, Payable: 70}, {Amount: 300, Remaining: 300, Payable: 300}}, statements[:2])
	next := read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Len(t, next.Statements, 2)
	require.Equal(t, "2026-03-17", next.Statements[0].DueOn)
	require.Equal(t, 70, next.Statements[0].Remaining)

	person.call(http.MethodPost, "/transfers", transfer(bank, card, 70, today), http.StatusNoContent)
	next = read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Len(t, next.Statements, 1)
	require.Equal(t, 300, next.Statements[0].Remaining)
}

func TestADebtFromBeforeTheCardWasRegisteredIsNotOverdue(t *testing.T) {
	type owed struct {
		Remaining int `json:"remaining_cents"`
		Carried   int `json:"carried_cents"`
	}
	type upcoming struct{ Statements []owed }
	person := newPerson(t)
	card := read[accountBody](t, person.call(http.MethodPost, "/accounts", object{
		"name": "Cartão", "initial_cents": -500, "card": object{"closing_day": 10, "due_day": 17},
	}, http.StatusCreated)).ID

	statements := read[[]owed](t, person.call(http.MethodGet, "/accounts/"+card+"/statements", nil, http.StatusOK))
	require.Equal(t, owed{Carried: 500}, statements[0], "it is still told")
	require.Empty(t, read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK)).Statements)

	person.call(http.MethodPost, "/transactions", entryIn(card, "saida", 300, "2026-04-05"), http.StatusCreated)
	next := read[upcoming](t, person.call(http.MethodGet, "/transactions/upcoming", nil, http.StatusOK))
	require.Equal(t, []owed{{Remaining: 300}}, next.Statements, "a purchase has a due day")
}

func TestATransferIsCorrected(t *testing.T) {
	person := newPerson(t)
	bank, wallet := person.createAccount("Banco", 1000), person.createAccount("Carteira", 0)
	savings := person.createAccount("Poupança", 0)
	person.call(http.MethodPost, "/transfers", transfer(bank, wallet, 300, today), http.StatusNoContent)
	path := "/transfers/" + read[[]struct{ ID string }](t, person.call(http.MethodGet, "/transfers", nil, http.StatusOK))[0].ID

	person.call(http.MethodPut, path, transfer(bank, savings, 200, today), http.StatusNoContent)
	require.Equal(t, map[string]int{"Banco": 800, "Carteira": 0, "Poupança": 200}, person.balances())

	person.call(http.MethodPut, path, transfer(bank, bank, 200, today), http.StatusUnprocessableEntity)
	person.call(http.MethodPut, path, transfer(bank, uuid.NewString(), 200, today), http.StatusUnprocessableEntity)
	person.call(http.MethodPut, "/transfers/"+uuid.NewString(), transfer(bank, savings, 1, today), http.StatusNotFound)
	person.another().call(http.MethodPut, path, transfer(bank, savings, 1, today), http.StatusNotFound)

	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, "2026-03-10"), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)
	person.call(http.MethodPut, path, transfer(bank, savings, 200, "2026-03-10"), http.StatusConflict)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.call(http.MethodPut, path, transfer(bank, savings, 200, "2026-05-10"), http.StatusConflict)
	require.Equal(t, 200, person.balances()["Poupança"])
}
