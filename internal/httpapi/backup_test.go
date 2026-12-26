package httpapi_test

import (
	"bytes"
	"encoding/json"
	"net/http"
	"net/http/httptest"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"
)

func TestBackupBringsEverythingBack(t *testing.T) {
	person := newPerson(t)
	pets := person.createCategory("Violão")
	person.call(http.MethodDelete, "/categories/"+person.createCategory("Velha"), nil, http.StatusNoContent)
	person.call(http.MethodPost, "/transactions", entry("Ração", pets, "saida", 12345, "2026-03-10"), http.StatusCreated)
	person.call(http.MethodPost, "/recurring", recurringEntry("Aluguel", 150000, 5), http.StatusCreated)
	person.apply("/recurring", "2026-03")
	bank, wallet := person.createAccount("Banco", 100), person.createAccount("Carteira", 0)
	person.createCard("Cartão", 25, 5)
	person.call(http.MethodPost, "/transactions", entryIn(bank, "saida", 7, "2026-04-02"), http.StatusCreated)
	person.call(http.MethodPost, "/transfers", transfer(bank, wallet, 50, today), http.StatusNoContent)
	person.call(http.MethodDelete, "/accounts/"+wallet, nil, http.StatusNoContent)
	person.call(http.MethodPost, "/months/2026-03/close", nil, http.StatusNoContent)
	person.createPlan(30000, 3, "2026-04-10")
	file := person.call(http.MethodGet, "/months/2026-03/export", nil, http.StatusOK)
	person.upload(http.StatusNoContent, map[string][]byte{"a.xlsx": file})
	backup := person.call(http.MethodGet, "/backup", nil, http.StatusOK)

	other := person.another()
	other.call(http.MethodPost, "/transactions", entry("Some", "outro", "saida", 1, "2026-03-10"), http.StatusCreated)
	before := other.call(http.MethodGet, "/backup", nil, http.StatusOK)
	other.call(http.MethodPut, "/backup?dry_run=true", json.RawMessage(backup), http.StatusNoContent)
	require.JSONEq(t, string(before), string(other.call(http.MethodGet, "/backup", nil, http.StatusOK)))

	other.call(http.MethodPut, "/backup", json.RawMessage(backup), http.StatusNoContent)
	require.JSONEq(t, string(backup), string(other.call(http.MethodGet, "/backup", nil, http.StatusOK)))
	require.Equal(t, map[string]int{"Banco": 43, "Carteira": 50, "Cartão": 0}, other.balances())
	require.Equal(t, 1, other.apply("/recurring", "2026-04"))
	require.JSONEq(t, string(person.call(http.MethodGet, "/archives", nil, http.StatusOK)),
		string(other.call(http.MethodGet, "/archives", nil, http.StatusOK)))
}

// The receipts alone may take 27 MB of the file, and the entries come on top of them.
func TestABackupMayBeLargerThanAnyOtherFile(t *testing.T) {
	person := newPerson(t)
	const largestFile, largestBackup = 32 << 20, 64 << 20
	padded := func(size int) json.RawMessage {
		return json.RawMessage("{" + strings.Repeat(" ", size-2) + "}")
	}
	send := func(content json.RawMessage) int {
		request := httptest.NewRequestWithContext(t.Context(), http.MethodPut, "/backup", bytes.NewReader(content))
		request.Header.Set("X-Owner-ID", person.owner)
		recorder := httptest.NewRecorder()
		person.handler.ServeHTTP(recorder, request)
		return recorder.Code
	}

	require.Equal(t, http.StatusNoContent, send(padded(largestFile+1)))
	require.Equal(t, http.StatusRequestEntityTooLarge, send(padded(largestBackup+1)))
}

func TestRefusedBackupChangesNothing(t *testing.T) {
	person := newPerson(t)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, today), http.StatusCreated)
	backup := read[map[string][]object](t, person.call(http.MethodGet, "/backup", nil, http.StatusOK))
	backup["transactions"] = append(backup["transactions"], backup["transactions"][0])

	person.call(http.MethodPut, "/backup", backup, http.StatusUnprocessableEntity)
	person.call(http.MethodPut, "/backup", object{"x": 1}, http.StatusBadRequest)
	require.Equal(t, 1, person.month("2026-04").Count)
}
