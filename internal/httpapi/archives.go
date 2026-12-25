package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const monthParameter = "month"

// ArchiveStore keeps the closed months and the imported files of every owner.
type ArchiveStore interface {
	CloseMonth(ctx context.Context, owner ledger.OwnerID, month calendar.Month, today calendar.Date) error
	ReopenMonth(ctx context.Context, owner ledger.OwnerID, month calendar.Month) error
	Archives(ctx context.Context, owner ledger.OwnerID) ([]ledger.Archive, error)
	ArchivedTotals(ctx context.Context, owner ledger.OwnerID) ([]ledger.ArchivedTotal, error)
	DeleteImport(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
	ClearHistory(ctx context.Context, owner ledger.OwnerID) error
}

func (a *api) archiveRoutes(mux *http.ServeMux) {
	mux.HandleFunc("POST /months/{month}/close", a.owned(a.handleClose))
	mux.HandleFunc("POST /months/{month}/reopen", a.owned(a.handleReopen))
	mux.HandleFunc("GET /archives", a.owned(a.handleHistory))
	mux.HandleFunc("DELETE /archives", a.owned(a.handleClearHistory))
	mux.HandleFunc("DELETE /archives/{id}", a.owned(a.handleDeleteImport))
}

func (a *api) handleClose(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	month, err := calendar.ParseMonth(r.PathValue(monthParameter))
	if err != nil {
		return ledger.ErrNotFound
	}
	if err := a.store.CloseMonth(r.Context(), owner, month, a.today()); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleReopen(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	month, err := calendar.ParseMonth(r.PathValue(monthParameter))
	if err != nil {
		return ledger.ErrNotFound
	}
	if err := a.store.ReopenMonth(r.Context(), owner, month); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleHistory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	archives, err := a.store.Archives(r.Context(), owner)
	if err != nil {
		return err
	}
	totals, err := a.store.ArchivedTotals(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.ViewHistory(archives, totals))
	return nil
}

func (a *api) handleClearHistory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	if err := a.store.ClearHistory(r.Context(), owner); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDeleteImport(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeleteImport(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}
