package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/category"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	idsField = "ids"
	// maxSelected is far above the entries of a month, which is what a person selects.
	maxSelected = 5000
)

func (a *api) selectionRoutes(mux *http.ServeMux) {
	mux.HandleFunc("POST /transactions/category", a.owned(a.handleSetCategory))
	mux.HandleFunc("POST /transactions/delete", a.owned(a.handleSelection(TransactionStore.Delete)))
	mux.HandleFunc("POST /transactions/restore", a.owned(a.handleSelection(TransactionStore.RestoreTransactions)))
}

func (a *api) handleSetCategory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	body, err := decode[struct {
		IDs      []uuid.UUID `json:"ids"`
		Category category.ID `json:"category"`
	}](r)
	if err != nil {
		return err
	}
	ids, err := checkSelection(body.IDs)
	if err != nil {
		return err
	}
	if body.Category == (category.ID{}) {
		return &ledger.FieldError{Field: categoryQuery}
	}
	if err := a.store.SetCategory(r.Context(), owner, ids, body.Category); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// handleSelection does the same to every entry of the request, or to none.
func (a *api) handleSelection(
	change func(store TransactionStore, ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID) error,
) ownedHandler {
	return func(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
		body, err := decode[struct {
			IDs []uuid.UUID `json:"ids"`
		}](r)
		if err != nil {
			return err
		}
		ids, err := checkSelection(body.IDs)
		if err != nil {
			return err
		}
		if err := change(a.store, r.Context(), owner, ids); err != nil {
			return err
		}
		w.WriteHeader(http.StatusNoContent)
		return nil
	}
}

// checkSelection returns each entry once.
func checkSelection(ids []uuid.UUID) ([]uuid.UUID, error) {
	if len(ids) == 0 || len(ids) > maxSelected {
		return nil, &ledger.FieldError{Field: idsField}
	}
	seen := make(map[uuid.UUID]struct{}, len(ids))
	unique := make([]uuid.UUID, 0, len(ids))
	for _, id := range ids {
		if _, isRepeated := seen[id]; !isRepeated {
			seen[id] = struct{}{}
			unique = append(unique, id)
		}
	}
	return unique, nil
}
