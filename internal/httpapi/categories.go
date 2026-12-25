package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/category"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// CategoryStore keeps the custom categories of every owner.
type CategoryStore interface {
	Categories(ctx context.Context, owner ledger.OwnerID) ([]ledger.Category, error)
	CreateCategory(ctx context.Context, owner ledger.OwnerID, input ledger.CategoryInput) (ledger.Category, error)
	RemoveCategory(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
}

func (a *api) categoryRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /categories", a.owned(a.handleCategories))
	mux.HandleFunc("POST /categories", a.owned(a.handleCreateCategory))
	mux.HandleFunc("DELETE /categories/{id}", a.owned(a.handleRemoveCategory))
}

func (a *api) handleCategories(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	custom, err := a.store.Categories(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.AllCategories(custom))
	return nil
}

func (a *api) handleCreateCategory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	input, err := decode[ledger.CategoryInput](r)
	if err != nil {
		return err
	}
	if input, err = input.Normalized(); err != nil {
		return err
	}
	created, err := a.store.CreateCategory(r.Context(), owner, input)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusCreated, created)
	return nil
}

// handleRemoveCategory takes the public identifier. A built-in category cannot
// be removed, so for this route it does not exist.
func (a *api) handleRemoveCategory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := category.Parse(r.PathValue(idParameter))
	if err != nil {
		return ledger.ErrNotFound
	}
	custom, isCustom := id.CustomID()
	if !isCustom {
		return ledger.ErrNotFound
	}
	if err := a.store.RemoveCategory(r.Context(), owner, custom); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}
