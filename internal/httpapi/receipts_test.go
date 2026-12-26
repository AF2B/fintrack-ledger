package httpapi_test

import (
	"bytes"
	"encoding/json"
	"net/http"
	"net/http/httptest"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const picture = "\x89PNG\r\n\x1a\n synthetic"

func receiptOf(id string) string { return "/transactions/" + id + "/receipt" }

func (p person) attach(id string, content []byte, wantStatus int) {
	p.t.Helper()
	request := httptest.NewRequestWithContext(p.t.Context(), http.MethodPut, receiptOf(id), bytes.NewReader(content))
	request.Header.Set("X-Owner-ID", p.owner)
	recorder := httptest.NewRecorder()
	p.handler.ServeHTTP(recorder, request)
	require.Equal(p.t, wantStatus, recorder.Code, recorder.Body.String())
}

// purchase records an entry of today and returns its ID.
func (p person) purchase() string {
	p.t.Helper()
	return read[struct{ ID string }](p.t, p.call(
		http.MethodPost, "/transactions", entry("Geladeira", "outro", "saida", 100, today), http.StatusCreated,
	)).ID
}

// proved tells which entries of this month have a receipt.
func (p person) proved() []bool {
	p.t.Helper()
	sheet := read[struct {
		Transactions []struct {
			HasReceipt bool `json:"has_receipt"`
		}
	}](p.t, p.call(http.MethodGet, "/transactions?month=2026-04", nil, http.StatusOK))
	proved := make([]bool, len(sheet.Transactions))
	for index, transaction := range sheet.Transactions {
		proved[index] = transaction.HasReceipt
	}
	return proved
}

func TestReceiptFollowsItsEntry(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	person.call(http.MethodGet, receiptOf(id), nil, http.StatusNotFound)
	require.Equal(t, []bool{false}, person.proved())

	person.attach(id, []byte("%PDF-1.7"), http.StatusNoContent)
	person.attach(id, []byte(picture), http.StatusNoContent)
	require.Equal(t, picture, string(person.call(http.MethodGet, receiptOf(id), nil, http.StatusOK)))
	require.Equal(t, []bool{true}, person.proved())
	person.another().call(http.MethodGet, receiptOf(id), nil, http.StatusNotFound)
	person.another().attach(id, []byte(picture), http.StatusNotFound)

	person.call(http.MethodDelete, "/transactions/"+id, nil, http.StatusNoContent)
	person.call(http.MethodPost, "/transactions/"+id+"/restore", nil, http.StatusNoContent)
	require.Equal(t, []bool{true}, person.proved(), "taken back with its receipt")

	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)
	person.attach(id, []byte(picture), http.StatusConflict)
	person.call(http.MethodDelete, receiptOf(id), nil, http.StatusConflict)
	person.call(http.MethodGet, receiptOf(id), nil, http.StatusOK)
	person.call(http.MethodPost, "/months/2026-04/reopen", nil, http.StatusNoContent)

	person.call(http.MethodDelete, receiptOf(id), nil, http.StatusNoContent)
	person.call(http.MethodDelete, receiptOf(id), nil, http.StatusNoContent)
	person.call(http.MethodGet, receiptOf(id), nil, http.StatusNotFound)

	person.attach(id, []byte(picture), http.StatusNoContent)
	person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
	person.call(http.MethodGet, receiptOf(id), nil, http.StatusNotFound)
}

func TestRefusedReceipts(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	person.attach(id, []byte("<html>"), http.StatusUnprocessableEntity)
	person.attach(id, nil, http.StatusUnprocessableEntity)

	largest := append([]byte(picture), make([]byte, ledger.MaxReceiptBytes-len(picture))...)
	person.attach(id, append(largest, 0), http.StatusRequestEntityTooLarge)
	for range ledger.MaxReceiptsBytes / ledger.MaxReceiptBytes {
		id = person.purchase()
		person.attach(id, largest, http.StatusNoContent)
	}
	person.attach(id, largest, http.StatusNoContent) // takes the place of the same file
	person.attach(person.purchase(), []byte(picture), http.StatusConflict)

	backup := person.call(http.MethodGet, "/backup", nil, http.StatusOK)
	other := person.another()
	other.call(http.MethodPut, "/backup", json.RawMessage(backup), http.StatusNoContent)
	require.True(t, bytes.Equal(backup, other.call(http.MethodGet, "/backup", nil, http.StatusOK)),
		"a full owner still has a backup that works")
}

func TestBackupLeavesOutTheReceiptOfADeletedEntry(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	person.attach(id, []byte(picture), http.StatusNoContent)
	person.call(http.MethodDelete, "/transactions/"+id, nil, http.StatusNoContent)

	backup := person.call(http.MethodGet, "/backup", nil, http.StatusOK)
	person.another().call(http.MethodPut, "/backup", json.RawMessage(backup), http.StatusNoContent)
}

func TestBackupRefusesLooseReceipts(t *testing.T) {
	person := newPerson(t)
	id := person.purchase()
	person.attach(id, []byte(picture), http.StatusNoContent)
	backup := read[map[string][]object](t, person.call(http.MethodGet, "/backup", nil, http.StatusOK))
	receipt := backup["receipts"][0]

	for name, receipts := range map[string][]object{
		"repeated":  {receipt, receipt},
		"no entry":  {{"transaction_id": person.owner, "content": receipt["content"]}},
		"no format": {{"transaction_id": id, "content": "AAAA"}},
	} {
		backup["receipts"] = receipts
		body := person.call(http.MethodPut, "/backup", backup, http.StatusUnprocessableEntity)
		require.Contains(t, string(body), "receipts[", name)
	}
	require.Equal(t, []bool{true}, person.proved())
}
