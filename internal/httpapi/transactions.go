package httpapi

import (
	"context"
	"errors"
	"net/http"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	searchQuery  = "search"
	tagQuery     = "tag"
	accountQuery = "account"
	// noAccount asks for the entries that are in no account.
	noAccount      = "none"
	categoryQuery  = "category"
	directionQuery = "direction"
	fromQuery      = "from"
	toQuery        = "to"
)

// TransactionStore keeps the entries of every owner.
type TransactionStore interface {
	Month(ctx context.Context, owner ledger.OwnerID, month calendar.Month) ([]ledger.Transaction, error)
	// Search visits every entry of every month, the newest first.
	Search(ctx context.Context, owner ledger.OwnerID, visit func(*ledger.Transaction)) error
	Months(ctx context.Context, owner ledger.OwnerID) ([]calendar.Month, error)
	Create(ctx context.Context, owner ledger.OwnerID, requestID *uuid.UUID, entry *ledger.Entry) (ledger.Transaction, error)
	Update(ctx context.Context, owner ledger.OwnerID, id uuid.UUID, entry *ledger.Entry) error
	SetCategory(ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID, id category.ID) error
	Delete(ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID) error
	RestoreTransactions(ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID) error
	Clear(ctx context.Context, owner ledger.OwnerID) error
}

func (a *api) transactionRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /months", a.owned(a.handleMonths))
	mux.HandleFunc("GET /months/{month}/changes", a.owned(a.handleChanges))
	mux.HandleFunc("GET /transactions", a.owned(a.handleMonth))
	mux.HandleFunc("GET /transactions/search", a.owned(a.handleSearch))
	mux.HandleFunc("POST /transactions", a.owned(a.handleCreate))
	mux.HandleFunc("PUT /transactions/{id}", a.owned(a.handleUpdate))
	mux.HandleFunc("DELETE /transactions/{id}", a.owned(a.handleDelete))
	mux.HandleFunc("POST /transactions/{id}/restore", a.owned(a.handleRestoreTransaction))
	mux.HandleFunc("DELETE /transactions", a.owned(a.handleClear))
}

// handleMonths lists the months a person can open: the current one and the next,
// to plan it, always, and every month with entries.
func (a *api) handleMonths(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	months, err := a.store.Months(r.Context(), owner)
	if err != nil {
		return err
	}
	current := a.today().Month()
	months = append(months, current, current.AddMonths(1))
	slices.SortFunc(months, func(left, right calendar.Month) int { return right.Compare(left) })
	months = slices.Compact(months)
	a.writeJSON(w, r, http.StatusOK, struct {
		Current calendar.Month   `json:"current"`
		Months  []calendar.Month `json:"months"`
	}{current, months})
	return nil
}

func (a *api) handleMonth(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	month, monthErr := queryMonth(r)
	filter, filterErr := readFilter(r)
	if err := errors.Join(monthErr, filterErr); err != nil {
		return err
	}
	transactions, err := a.store.Month(r.Context(), owner, month)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.ViewMonth(month, transactions, filter))
	return nil
}

// handleChanges compares the expenses of a month with the ones of the month before.
func (a *api) handleChanges(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	month, err := calendar.ParseMonth(r.PathValue(monthParameter))
	if err != nil {
		return ledger.ErrNotFound
	}
	current, err := a.store.Month(r.Context(), owner, month)
	if err != nil {
		return err
	}
	previous, err := a.store.Month(r.Context(), owner, month.AddMonths(-1))
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.CompareMonths(month, current, previous, a.today()))
	return nil
}

// handleSearch looks for entries in every month, closed ones included.
func (a *api) handleSearch(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	filter, err := readFilter(r)
	if err != nil {
		return err
	}
	search := ledger.NewSearch(filter)
	if err := a.store.Search(r.Context(), owner, search.Visit); err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, search.Found())
	return nil
}

func (a *api) handleCreate(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	key, err := requestKey(r)
	if err != nil {
		return err
	}
	entry, err := readEntry(r)
	if err != nil {
		return err
	}
	created, err := a.store.Create(r.Context(), owner, key, entry)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusCreated, created)
	return nil
}

func (a *api) handleUpdate(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	entry, err := readEntry(r)
	if err != nil {
		return err
	}
	if err := a.store.Update(r.Context(), owner, id, entry); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDelete(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.Delete(r.Context(), owner, []uuid.UUID{id}); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// handleRestoreTransaction takes back an entry that was just deleted.
func (a *api) handleRestoreTransaction(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.RestoreTransactions(r.Context(), owner, []uuid.UUID{id}); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleClear(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	if err := a.store.Clear(r.Context(), owner); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func readEntry(r *http.Request) (*ledger.Entry, error) {
	entry, err := decode[ledger.Entry](r)
	if err != nil {
		return nil, err
	}
	return entry.Normalized()
}

// parseAccount accepts the word that stands for the absence of an account.
func parseAccount(value string) (uuid.UUID, error) {
	if value == noAccount {
		return uuid.Nil, nil
	}
	return uuid.Parse(value)
}

func readFilter(r *http.Request) (*ledger.Filter, error) {
	categoryID, categoryErr := optionalQuery(r, categoryQuery, category.Parse)
	withoutAccount := r.URL.Query().Get(accountQuery) == noAccount
	account, accountErr := optionalQuery(r, accountQuery, parseAccount)
	direction, directionErr := optionalQuery(r, directionQuery, flow.Parse)
	from, fromErr := optionalQuery(r, fromQuery, calendar.ParseDate)
	to, toErr := optionalQuery(r, toQuery, calendar.ParseDate)
	return &ledger.Filter{
		Search:         r.URL.Query().Get(searchQuery),
		Tag:            r.URL.Query().Get(tagQuery),
		Category:       categoryID,
		Account:        account,
		WithoutAccount: withoutAccount,
		Direction:      direction,
		From:           from,
		To:             to,
	}, errors.Join(categoryErr, accountErr, directionErr, fromErr, toErr)
}
