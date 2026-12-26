package httpapi

import (
	"context"
	"fmt"
	"net/http"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// maxListedTransfers is what a person reads to check the last months.
const maxListedTransfers = 100

// closingParameter is the day a statement closes.
const closingParameter = "closing"

// AccountStore keeps the accounts of every owner, and the money that moves
// between them.
type AccountStore interface {
	Accounts(ctx context.Context, owner ledger.OwnerID, today calendar.Date) ([]ledger.AccountBalance, error)
	CreateAccount(ctx context.Context, owner ledger.OwnerID, input ledger.AccountInput) (ledger.Account, error)
	UpdateAccount(ctx context.Context, owner ledger.OwnerID, id uuid.UUID, input ledger.AccountInput) error
	RemoveAccount(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
	SetAccount(ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID, account uuid.UUID) error
	AccountEntries(ctx context.Context, owner ledger.OwnerID, ids []uuid.UUID, first, last calendar.Month) ([]ledger.Transaction, error)
	LatestTransfers(ctx context.Context, owner ledger.OwnerID, limit int) ([]ledger.Transfer, error)
	CreateTransfer(ctx context.Context, owner ledger.OwnerID, requestID *uuid.UUID, input *ledger.TransferInput) error
	UpdateTransfer(ctx context.Context, owner ledger.OwnerID, id uuid.UUID, input *ledger.TransferInput) error
	DeleteTransfer(ctx context.Context, owner ledger.OwnerID, id uuid.UUID) error
}

func (a *api) accountRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /accounts", a.owned(a.handleAccounts))
	mux.HandleFunc("POST /accounts", a.owned(a.handleCreateAccount))
	mux.HandleFunc("PUT /accounts/{id}", a.owned(a.handleUpdateAccount))
	mux.HandleFunc("DELETE /accounts/{id}", a.owned(a.handleRemoveAccount))
	mux.HandleFunc("GET /accounts/{id}/statements", a.owned(a.handleStatements))
	mux.HandleFunc("GET /accounts/{id}/statements/{closing}", a.owned(a.handleStatementEntries))
	mux.HandleFunc("POST /transactions/account", a.owned(a.handleSetAccount))
	mux.HandleFunc("GET /transfers", a.owned(a.handleTransfers))
	mux.HandleFunc("POST /transfers", a.owned(a.handleCreateTransfer))
	mux.HandleFunc("PUT /transfers/{id}", a.owned(a.handleUpdateTransfer))
	mux.HandleFunc("DELETE /transfers/{id}", a.owned(a.handleDeleteTransfer))
}

func (a *api) handleAccounts(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	accounts, err := a.store.Accounts(r.Context(), owner, a.today())
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, accounts)
	return nil
}

func (a *api) handleCreateAccount(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	input, err := decode[ledger.AccountInput](r)
	if err != nil {
		return err
	}
	if input, err = input.Normalized(); err != nil {
		return err
	}
	created, err := a.store.CreateAccount(r.Context(), owner, input)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusCreated, created)
	return nil
}

func (a *api) handleUpdateAccount(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	input, err := decode[ledger.AccountInput](r)
	if err != nil {
		return err
	}
	if input, err = input.Normalized(); err != nil {
		return err
	}
	if err := a.store.UpdateAccount(r.Context(), owner, id, input); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleRemoveAccount(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.RemoveAccount(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// handleStatements answers an empty list for an account that is not a card.
func (a *api) handleStatements(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	today := a.today()
	account, err := a.accountOf(r, owner, today)
	if err != nil {
		return err
	}
	if account.Card == nil {
		a.writeJSON(w, r, http.StatusOK, []ledger.Statement{})
		return nil
	}
	first, last := account.Card.Window(today)
	entries, err := a.store.AccountEntries(r.Context(), owner, []uuid.UUID{account.ID}, first, last)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, account.Card.Statements(today, account.Position, entries))
	return nil
}

// handleStatementEntries lists what is in one statement, told by the day it closes.
func (a *api) handleStatementEntries(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	closesOn, err := calendar.ParseDate(r.PathValue(closingParameter))
	if err != nil {
		return fmt.Errorf("%w: %w", ledger.ErrNotFound, err)
	}
	account, err := a.accountOf(r, owner, a.today())
	if err != nil {
		return err
	}
	if account.Card == nil {
		return ledger.ErrNotFound
	}
	last := closesOn.Month()
	entries, err := a.store.AccountEntries(r.Context(), owner, []uuid.UUID{account.ID}, last.AddMonths(-1), last)
	if err != nil {
		return err
	}
	found, err := account.Card.StatementEntries(closesOn, entries)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, found)
	return nil
}

// accountOf returns the account that the address names.
func (a *api) accountOf(
	r *http.Request,
	owner ledger.OwnerID,
	today calendar.Date,
) (*ledger.AccountBalance, error) {
	id, err := pathID(r)
	if err != nil {
		return nil, err
	}
	accounts, err := a.store.Accounts(r.Context(), owner, today)
	if err != nil {
		return nil, err
	}
	place := slices.IndexFunc(accounts, func(account ledger.AccountBalance) bool { return account.ID == id })
	if place < 0 {
		return nil, ledger.ErrNotFound
	}
	return &accounts[place], nil
}

// handleSetAccount takes the entries out of any account when the request names
// none.
func (a *api) handleSetAccount(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	body, err := decode[struct {
		IDs     []uuid.UUID `json:"ids"`
		Account uuid.UUID   `json:"account"`
	}](r)
	if err != nil {
		return err
	}
	ids, err := checkSelection(body.IDs)
	if err != nil {
		return err
	}
	if err := a.store.SetAccount(r.Context(), owner, ids, body.Account); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleTransfers(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	transfers, err := a.store.LatestTransfers(r.Context(), owner, maxListedTransfers)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, transfers)
	return nil
}

func (a *api) handleCreateTransfer(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	key, err := requestKey(r)
	if err != nil {
		return err
	}
	body, err := decode[ledger.TransferInput](r)
	if err != nil {
		return err
	}
	input, err := body.Normalized()
	if err != nil {
		return err
	}
	if err := a.store.CreateTransfer(r.Context(), owner, key, input); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleUpdateTransfer(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	body, err := decode[ledger.TransferInput](r)
	if err != nil {
		return err
	}
	input, err := body.Normalized()
	if err != nil {
		return err
	}
	if err := a.store.UpdateTransfer(r.Context(), owner, id, input); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDeleteTransfer(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeleteTransfer(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}
