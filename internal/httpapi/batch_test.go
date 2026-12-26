package httpapi_test

import (
	"net/http"
	"strings"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"
)

const statement = "Data;Descrição;Valor\n" +
	"10/04/2026;UBER *TRIP 8842;-25,00\n" +
	"11/04/2026;COMPRA HORTIFRUTI;-90,00\n" +
	"12/04/2026;PIX JOANA;-10,00\n" +
	"01/03/2026;Aluguel;-1.500,00\n"

type reviewedLine struct {
	Description string `json:"description"`
	Category    string `json:"category"`
	Repeats     string `json:"repeats"`
	Closed      bool   `json:"closed"`
}

func (p person) review(content string) []reviewedLine {
	p.t.Helper()
	body := read[struct{ Entries []reviewedLine }](p.t, p.uploadTo(
		"/transactions/review", http.StatusOK, map[string][]byte{"banco.csv": []byte(content)},
	))
	return body.Entries
}

func TestReviewedFileRecordsNothing(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("Feira", "mercado", "saida", 9000, "2026-04-11"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("Pix Joana", "lazer", "saida", 1, "2026-04-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, "2026-03-01"), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)

	require.Equal(t, []reviewedLine{
		{"Aluguel", "moradia", "", true},
		{"UBER *TRIP 8842", "transporte", "", false},
		{"COMPRA HORTIFRUTI", "mercado", "Feira", false},
		{"PIX JOANA", "lazer", "", false},
	}, person.review(statement))

	require.Equal(t, 2, person.month("2026-04").Count)
	require.Equal(t, 1, person.month("2026-03").Count)
	require.Empty(t, person.another().review(statement)[2].Repeats)
}

func TestReviewRefusesWhatNobodyCanReview(t *testing.T) {
	person := newPerson(t)
	const path = "/transactions/review"
	person.uploadTo(path, http.StatusUnprocessableEntity, nil)
	person.uploadTo(path, http.StatusUnprocessableEntity, map[string][]byte{"a.csv": []byte("x")})

	long := "Data;Valor\n" + strings.Repeat("10/04/2026;-1,00\n", 5001)
	refused := read[struct {
		Lines []struct{ File, Column string }
	}](t, person.uploadTo(
		path, http.StatusUnprocessableEntity, map[string][]byte{"longo.csv": []byte(long)},
	))
	require.Equal(t, "longo.csv", refused.Lines[0].File)
	require.Contains(t, refused.Lines[0].Column, "5.000")
}

func TestBatchIsRecordedOnce(t *testing.T) {
	person := newPerson(t)
	const path = "/transactions/batch"
	key := uuid.NewString()
	coffee := entry("Café", "alimentacao", "saida", 500, today)
	batch := object{"entries": []object{coffee, coffee, entry("Maio", "outro", "saida", 1, "2026-05-01")}}

	person.callOnce(http.MethodPost, path, key, batch, http.StatusNoContent)
	person.callOnce(http.MethodPost, path, key, batch, http.StatusNoContent)
	require.Equal(t, 2, person.month("2026-04").Count)
	require.Equal(t, 1, person.month("2026-05").Count)

	person.callOnce(http.MethodPost, path, key, object{"entries": []object{coffee}}, http.StatusConflict)
	person.another().callOnce(http.MethodPost, path, key, batch, http.StatusNoContent)
	person.call(http.MethodPost, path, batch, http.StatusNoContent)
	require.Equal(t, 4, person.month("2026-04").Count)
}

func TestBatchIsAllOrNothing(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, "2026-03-01"), http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)
	good := entry("Café", "outro", "saida", 500, today)
	unknown := "custom-" + uuid.NewString()

	tests := []struct {
		name    string
		entries []object
		want    int
	}{
		{"empty", nil, http.StatusUnprocessableEntity},
		{"invalid entry", []object{good, entry("", "outro", "saida", 1, today)}, http.StatusUnprocessableEntity},
		{"closed month", []object{good, entry("x", "outro", "saida", 1, "2026-03-31")}, http.StatusConflict},
		{"unknown category", []object{good, entry("x", unknown, "saida", 1, today)}, http.StatusUnprocessableEntity},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			person.call(http.MethodPost, "/transactions/batch", object{"entries": test.entries}, test.want)
			require.Zero(t, person.month("2026-04").Count)
		})
	}
	person.callOnce(http.MethodPost, "/transactions/batch", "x", object{"entries": []object{good}}, http.StatusBadRequest)
	person.call(http.MethodPost, "/transactions/batch", object{"nope": 1}, http.StatusBadRequest)
}

// The month file only has the name of the account, which now belongs to another one.
func TestReviewKnowsAnAccountThatWasCreatedAgain(t *testing.T) {
	person := newPerson(t)
	spent := entry("Feira", "mercado", "saida", 9000, "2026-04-11")
	spent["account"] = person.createAccount("Banco", 0)
	person.call(http.MethodPost, "/transactions", spent, http.StatusCreated)
	person.call(http.MethodDelete, "/accounts/"+spent["account"].(string), nil, http.StatusNoContent)
	person.createAccount("banco", 0)
	file := person.call(http.MethodGet, "/months/2026-04/export", nil, http.StatusOK)

	body := read[struct{ Entries []reviewedLine }](t, person.uploadTo(
		"/transactions/review", http.StatusOK, map[string][]byte{"abril.xlsx": file},
	))

	require.Equal(t, "Feira", body.Entries[0].Repeats)
}
