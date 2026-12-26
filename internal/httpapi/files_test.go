package httpapi_test

import (
	"bytes"
	"mime/multipart"
	"net/http"
	"net/http/httptest"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// upload archives files, by name, and checks the status.
func (p person) upload(wantStatus int, files map[string][]byte) []byte {
	p.t.Helper()
	return p.uploadTo("/archives", wantStatus, files)
}

// uploadTo is upload to any address that receives files.
func (p person) uploadTo(path string, wantStatus int, files map[string][]byte) []byte {
	p.t.Helper()
	var body bytes.Buffer
	form := multipart.NewWriter(&body)
	for name, content := range files {
		part, err := form.CreateFormFile("files", name)
		require.NoError(p.t, err)
		_, err = part.Write(content)
		require.NoError(p.t, err)
	}
	require.NoError(p.t, form.Close())
	request := httptest.NewRequestWithContext(p.t.Context(), http.MethodPost, path, &body)
	request.Header.Set("X-Owner-ID", p.owner)
	request.Header.Set("Content-Type", form.FormDataContentType())
	recorder := httptest.NewRecorder()
	p.handler.ServeHTTP(recorder, request)
	require.Equal(p.t, wantStatus, recorder.Code, recorder.Body.String())
	return recorder.Body.Bytes()
}

func TestExportedMonthCanBeImported(t *testing.T) {
	person := newPerson(t)
	pets := person.createCategory("Violão")
	person.call(http.MethodPost, "/transactions", entry("Ração", pets, "saida", 12345, "2026-04-10"), http.StatusCreated)
	file := person.call(http.MethodGet, "/months/2026-04/export", nil, http.StatusOK)

	person.upload(http.StatusNoContent, map[string][]byte{"a.xlsx": file, "b.xlsx": file})
	person.upload(http.StatusNoContent, map[string][]byte{"a.xlsx": file})

	history := person.history()
	require.Len(t, history.Archives, 2)
	require.Equal(t, "importacao", history.Archives[0].Origin)
	require.Equal(t, -12345, history.Archives[0].Summary.Balance)
	require.Equal(t, 1, person.month("2026-04").Count, "an import is history only")

	person.call(http.MethodDelete, "/archives/"+history.Archives[0].ID, nil, http.StatusNoContent)
	require.Len(t, person.history().Archives, 1)
	require.NotEmpty(t, person.call(http.MethodGet, "/archives/export", nil, http.StatusOK))
	archived := read[[]struct{ Description string }](t, person.call(http.MethodGet, "/archives/transactions", nil, http.StatusOK))
	require.Equal(t, "Ração", archived[0].Description)
}

func TestImportedEntriesGoToTheAccountThatTheFileNames(t *testing.T) {
	person := newPerson(t)
	bank := person.createAccount("Banco", 10000)
	file := map[string][]byte{"casa.csv": []byte("Data;Descrição;Valor;Conta\n" +
		"10/04/2026;Mercado;-25,00;banco\n" +
		"11/04/2026;Feira;-1,00;Nubank\n")}
	type line struct{ Account, Note string }
	want := []line{{Account: bank}, {Note: "Conta no arquivo: Nubank"}}

	reviewed := read[struct{ Entries []line }](t, person.uploadTo("/transactions/review", http.StatusOK, file))
	require.Equal(t, want, reviewed.Entries)
	require.Equal(t, map[string]int{"Banco": 10000}, person.balances(), "a review records nothing")
	unknown := read[struct {
		Entries []struct {
			Account *ledger.UnknownAccount `json:"unknown_account"`
		}
	}](t, person.uploadTo("/transactions/review", http.StatusOK, file))
	require.Nil(t, unknown.Entries[0].Account)
	require.Equal(t, &ledger.UnknownAccount{Name: "Nubank"}, unknown.Entries[1].Account)

	stranger := read[struct{ Entries []line }](
		t, person.another().uploadTo("/transactions/review", http.StatusOK, file),
	)
	require.Empty(t, stranger.Entries[0].Account)

	person.upload(http.StatusNoContent, file)
	person.upload(http.StatusNoContent, file)
	require.Equal(t, map[string]int{"Banco": 7500}, person.balances(), "the second one replaces the first")
	archived := read[[]line](t, person.call(http.MethodGet, "/archives/transactions", nil, http.StatusOK))
	require.ElementsMatch(t, want, archived)
}

func TestImportIsAllOrNothing(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
	file := person.call(http.MethodGet, "/months/2026-04/export", nil, http.StatusOK)

	body := read[struct{ Lines []struct{ File string } }](t, person.upload(
		http.StatusUnprocessableEntity, map[string][]byte{"good.xlsx": file, "bad.xlsx": []byte("x")},
	))
	require.Equal(t, "bad.xlsx", body.Lines[0].File)
	require.Empty(t, person.history().Archives)

	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.upload(http.StatusConflict, map[string][]byte{"good.xlsx": file, "2026-04.xlsx": file})
	require.Len(t, person.history().Archives, 1)
	person.upload(http.StatusUnprocessableEntity, nil)

	same := read[struct{ Lines []struct{ File string } }](t, person.upload(
		http.StatusUnprocessableEntity, map[string][]byte{"a.xlsx": file, "other/a.xlsx": file},
	))
	require.Equal(t, "a.xlsx", same.Lines[0].File, "one would replace the other")
	require.Len(t, person.history().Archives, 1)
}
