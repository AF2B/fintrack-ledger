package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// descriptionQuery is what a person wrote about an entry.
const descriptionQuery = "description"

// CategoryStore keeps the custom categories of every owner.
type CategoryStore interface {
	Categories(ctx context.Context, owner ledger.OwnerID) ([]ledger.Category, error)
	CreateCategory(ctx context.Context, owner ledger.OwnerID, input ledger.CategoryInput) (ledger.Category, error)
	RemoveCategory(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
}

func (a *api) categoryRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /categories", a.owned(a.handleCategories))
	mux.HandleFunc("GET /categories/suggestion", a.owned(a.handleSuggestion))
	mux.HandleFunc("POST /categories", a.owned(a.handleCreateCategory))
	mux.HandleFunc("DELETE /categories/{id}", a.owned(a.handleRemoveCategory))
}

func (a *api) handleCategories(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	categories, err := a.allCategories(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, categories)
	return nil
}

// handleSuggestion tells the category that an entry probably has. An expense comes
// first, since it is what people record the most. Without a guess, both fields are
// null.
func (a *api) handleSuggestion(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	categories, err := a.allCategories(r.Context(), owner)
	if err != nil {
		return err
	}
	uses, err := a.store.CategoryUses(r.Context(), owner)
	if err != nil {
		return err
	}
	suggestions := ledger.NewSuggestions(uses, categories)
	description := r.URL.Query().Get(descriptionQuery)

	var suggestion struct {
		Category  *category.ID    `json:"category"`
		Direction *flow.Direction `json:"direction"`
	}
	for _, direction := range []flow.Direction{flow.Expense, flow.Income} {
		if id := suggestions.For(description, direction); id != category.Other {
			suggestion.Category, suggestion.Direction = &id, &direction
			break
		}
	}
	a.writeJSON(w, r, http.StatusOK, suggestion)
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
