package httpapi

import (
	"context"
	"errors"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/sheet"
)

const (
	entriesField = "entries"
	// maxBatchEntries is years of statements, and still a list that a person can
	// review. More than that belongs to the history.
	maxBatchEntries = 5000
	// problemTooMany is read by the person.
	problemTooMany = "mais de 5.000 lançamentos: divida em arquivos menores, ou importe no Histórico"
)

// BatchStore records many entries at once.
type BatchStore interface {
	MonthRange(
		ctx context.Context,
		owner ledger.OwnerID,
		first, last calendar.Month,
	) ([]ledger.Transaction, error)
	CreateBatch(ctx context.Context, owner ledger.OwnerID, requestID *uuid.UUID, entries []ledger.Entry) error
}

func (a *api) batchRoutes(mux *http.ServeMux) {
	mux.HandleFunc("POST "+reviewPath, a.owned(a.handleReview))
	mux.HandleFunc("POST "+batchPath, a.owned(a.handleBatch))
}

// handleReview reads files and records nothing: the person chooses which entries
// to send to [api.handleBatch].
func (a *api) handleReview(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	files, accounts, err := a.readFiles(r, owner)
	if err != nil {
		return err
	}
	first, last, count := spanOf(files)
	if count > maxBatchEntries {
		return &sheet.LineError{File: files[0].Name, Column: problemTooMany}
	}
	// The months around may have the day of a purchase that the bank recorded later.
	stored, err := a.store.MonthRange(r.Context(), owner, first.AddMonths(-1), last.AddMonths(1))
	if err != nil {
		return err
	}
	entries := ledger.ReviewFiles(files, stored, accounts)
	for index := range entries {
		if entries[index].Account == uuid.Nil {
			entries[index].Unknown = sheet.UnknownAccount(entries[index].Note)
		}
	}
	a.writeJSON(w, r, http.StatusOK, struct {
		Entries []ledger.ReviewedEntry `json:"entries"`
	}{entries})
	return nil
}

// handleBatch records every entry of the request, or none of them.
func (a *api) handleBatch(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	key, err := requestKey(r)
	if err != nil {
		return err
	}
	body, err := decode[struct {
		Entries []ledger.Entry `json:"entries"`
	}](r)
	if err != nil {
		return err
	}
	if len(body.Entries) == 0 || len(body.Entries) > maxBatchEntries {
		return &ledger.FieldError{Field: entriesField}
	}
	var problems []error // nil on purpose: almost always empty
	for index := range body.Entries {
		normalized, err := body.Entries[index].Normalized()
		if err != nil {
			problems = append(problems, err)
			continue
		}
		body.Entries[index] = *normalized
	}
	if err := errors.Join(problems...); err != nil {
		return err
	}
	if err := a.store.CreateBatch(r.Context(), owner, key, body.Entries); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// spanOf returns the first and the last month of the files, and how many entries
// they have. A file that was read has at least one.
func spanOf(files []ledger.ImportedFile) (first, last calendar.Month, count int) {
	for index := range files {
		for entry := range files[index].Entries {
			month := files[index].Entries[entry].Date.Month()
			if count == 0 || month.Compare(first) < 0 {
				first = month
			}
			if count == 0 || month.Compare(last) > 0 {
				last = month
			}
			count++
		}
	}
	return first, last, count
}
