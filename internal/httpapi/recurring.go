package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// RecurringStore keeps the recurring entries of every owner.
type RecurringStore interface {
	Recurring(ctx context.Context, owner ledger.OwnerID) ([]ledger.Recurring, error)
	CreateRecurring(ctx context.Context, owner ledger.OwnerID, input *ledger.RecurringInput, source uuid.UUID) (ledger.Recurring, error)
	UpdateRecurring(ctx context.Context, owner ledger.OwnerID, id uuid.UUID, input *ledger.RecurringInput) error
	DeleteRecurring(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
	ApplyRecurring(ctx context.Context, owner ledger.OwnerID, month calendar.Month, only *uuid.UUID) (int, error)
}

// newRecurring is a recurring entry, and the entry that a person decided to repeat.
type newRecurring struct {
	ledger.RecurringInput

	// Source already is the entry of its month. The zero value is none.
	Source uuid.UUID `json:"source,omitzero"`
}

func (a *api) recurringRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /recurring", a.owned(a.handleRecurring))
	mux.HandleFunc("GET /recurring/summary", a.owned(a.handleRecurringSummary))
	mux.HandleFunc("POST /recurring", a.owned(a.handleCreateRecurring))
	mux.HandleFunc("PUT /recurring/{id}", a.owned(a.handleUpdateRecurring))
	mux.HandleFunc("DELETE /recurring/{id}", a.owned(a.handleDeleteRecurring))
	mux.HandleFunc("POST /recurring/apply", a.owned(a.handleApplyAll))
	mux.HandleFunc("POST /recurring/{id}/apply", a.owned(a.handleApplyOne))
}

func (a *api) handleRecurring(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	recurring, err := a.store.Recurring(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, recurring)
	return nil
}

func (a *api) handleRecurringSummary(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	recurring, err := a.store.Recurring(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.SummarizeRecurring(recurring))
	return nil
}

func (a *api) handleCreateRecurring(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	body, err := decode[newRecurring](r)
	if err != nil {
		return err
	}
	input, err := body.Normalized()
	if err != nil {
		return err
	}
	created, err := a.store.CreateRecurring(r.Context(), owner, input, body.Source)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusCreated, created)
	return nil
}

func (a *api) handleUpdateRecurring(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	input, err := readRecurring(r)
	if err != nil {
		return err
	}
	if err := a.store.UpdateRecurring(r.Context(), owner, id, input); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDeleteRecurring(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeleteRecurring(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleApplyAll(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	return a.applyRecurring(w, r, owner, nil)
}

func (a *api) handleApplyOne(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	return a.applyRecurring(w, r, owner, &id)
}

func (a *api) applyRecurring(
	w http.ResponseWriter,
	r *http.Request,
	owner ledger.OwnerID,
	only *uuid.UUID,
) error {
	month, err := queryMonth(r)
	if err != nil {
		return err
	}
	created, err := a.store.ApplyRecurring(r.Context(), owner, month, only)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, struct {
		Created int `json:"created"`
	}{created})
	return nil
}

func readRecurring(r *http.Request) (*ledger.RecurringInput, error) {
	input, err := decode[ledger.RecurringInput](r)
	if err != nil {
		return nil, err
	}
	return input.Normalized()
}
