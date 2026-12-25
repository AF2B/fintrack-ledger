package httpapi

import (
	"context"
	"errors"
	"net/http"
	"strconv"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// PlanStore keeps the installment plans of every owner.
type PlanStore interface {
	CreatePlan(ctx context.Context, owner ledger.OwnerID, requestID *uuid.UUID, installments []ledger.Entry) error
	Installments(ctx context.Context, owner ledger.OwnerID) ([]ledger.Transaction, error)
	SettlePlan(ctx context.Context, owner ledger.OwnerID, planID uuid.UUID, today calendar.Date) error
	AnticipateInstallment(ctx context.Context, owner ledger.OwnerID, planID uuid.UUID, seenAhead int, today calendar.Date) error
	DeletePlan(ctx context.Context, owner ledger.OwnerID, planID uuid.UUID) error
}

// planInput is an entry whose amount is the total of the plan.
type planInput struct {
	ledger.Entry

	Installments int `json:"installments"`
}

func (a *api) planRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /installment-plans", a.owned(a.handlePlans))
	mux.HandleFunc("POST /installment-plans", a.owned(a.handleCreatePlan))
	mux.HandleFunc("DELETE /installment-plans/{id}", a.owned(a.handleDeletePlan))
	mux.HandleFunc("POST /installment-plans/{id}/settle", a.owned(a.handleSettle))
	mux.HandleFunc("POST /installment-plans/{id}/anticipate", a.owned(a.handleAnticipate))
}

func (a *api) handlePlans(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	installments, err := a.store.Installments(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.OpenPlans(installments, a.today()))
	return nil
}

func (a *api) handleCreatePlan(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	key, err := requestKey(r)
	if err != nil {
		return err
	}
	input, err := decode[planInput](r)
	if err != nil {
		return err
	}
	entry, err := input.Normalized()
	if err != nil {
		return err
	}
	installments, err := entry.Installments(input.Installments)
	if err != nil {
		return err
	}
	if err := a.store.CreatePlan(r.Context(), owner, key, installments); err != nil {
		return err
	}
	w.WriteHeader(http.StatusCreated)
	return nil
}

func (a *api) handleDeletePlan(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeletePlan(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleSettle(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.SettlePlan(r.Context(), owner, id, a.today()); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// handleAnticipate moves one installment. A client that tells how many remained on
// the screen can send the request again without moving another.
func (a *api) handleAnticipate(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, idErr := pathID(r)
	seenAhead, queryErr := optionalQuery(r, remainingQuery, strconv.Atoi)
	if err := errors.Join(idErr, queryErr); err != nil {
		return err
	}
	if err := a.store.AnticipateInstallment(r.Context(), owner, id, seenAhead, a.today()); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}
