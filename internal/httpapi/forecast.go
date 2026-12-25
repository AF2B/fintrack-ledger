package httpapi

import (
	"context"
	"net/http"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// ForecastStore reads what the next days and months already have.
type ForecastStore interface {
	BalanceBefore(ctx context.Context, owner ledger.OwnerID, month calendar.Month) (money.Cents, error)
	MonthRange(ctx context.Context, owner ledger.OwnerID, first, last calendar.Month) ([]ledger.Transaction, error)
	Recurring(ctx context.Context, owner ledger.OwnerID) ([]ledger.Recurring, error)
}

func (a *api) forecastRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /months/forecast", a.owned(a.handleForecast))
	mux.HandleFunc("GET /transactions/upcoming", a.owned(a.handleUpcoming))
}

func (a *api) handleForecast(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	first := a.today().Month()
	starting, err := a.store.BalanceBefore(r.Context(), owner, first)
	if err != nil {
		return err
	}
	transactions, err := a.store.MonthRange(r.Context(), owner, first, first.AddMonths(ledger.ForecastMonths-1))
	if err != nil {
		return err
	}
	recurring, err := a.store.Recurring(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.NewForecast(starting, first, transactions, recurring))
	return nil
}

func (a *api) handleUpcoming(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	today := a.today()
	transactions, err := a.store.MonthRange(r.Context(), owner, today.Month(), ledger.UpcomingEnd(today).Month())
	if err != nil {
		return err
	}
	recurring, err := a.store.Recurring(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, struct {
		Days     int                    `json:"days"`
		Expenses []ledger.ExpectedEntry `json:"expenses"`
	}{ledger.UpcomingDays, ledger.Upcoming(today, transactions, recurring)})
	return nil
}
