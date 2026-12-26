package httpapi

import (
	"context"
	"net/http"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// ForecastStore reads what the next days and months already have.
type ForecastStore interface {
	BalanceBefore(ctx context.Context, owner ledger.OwnerID, month calendar.Month) (money.Cents, error)
	MonthRange(ctx context.Context, owner ledger.OwnerID, first, last calendar.Month) ([]ledger.Transaction, error)
	Recurring(ctx context.Context, owner ledger.OwnerID) ([]ledger.Recurring, error)
	LivingCost(ctx context.Context, owner ledger.OwnerID, first, last calendar.Month) (map[calendar.Month]money.Cents, error)
}

func (a *api) forecastRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /months/forecast", a.owned(a.handleForecast))
	mux.HandleFunc("POST /months/simulation", a.owned(a.handleSimulation))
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

// handleSimulation records nothing: it is a POST because of the size of a scenario.
func (a *api) handleSimulation(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	scenario, err := decode[ledger.Scenario](r)
	if err != nil {
		return err
	}
	today := a.today()
	if err := scenario.Check(today); err != nil {
		return err
	}
	known, err := a.known(r.Context(), owner, today.Month(), today.Month().AddMonths(scenario.Months-1))
	if err != nil {
		return err
	}
	simulation, err := ledger.Simulate(today, known, &scenario)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, simulation)
	return nil
}

// known reads what a simulation starts from.
func (a *api) known(
	ctx context.Context,
	owner ledger.OwnerID,
	first calendar.Month,
	last calendar.Month,
) (*ledger.Known, error) {
	known := &ledger.Known{}
	var err error
	if known.Starting, err = a.store.BalanceBefore(ctx, owner, first); err != nil {
		return nil, err
	}
	if known.Transactions, err = a.store.MonthRange(ctx, owner, first, last); err != nil {
		return nil, err
	}
	if known.Recurring, err = a.store.Recurring(ctx, owner); err != nil {
		return nil, err
	}
	if known.Living, err = a.store.LivingCost(ctx, owner, first.AddMonths(-ledger.LivingMonths), first); err != nil {
		return nil, err
	}
	if known.Accounts, err = a.store.Accounts(ctx, owner, a.today()); err != nil {
		return nil, err
	}
	known.CardEntries, err = a.cardEntries(ctx, owner, known.Accounts)
	return known, err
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
	accounts, err := a.store.Accounts(r.Context(), owner, today)
	if err != nil {
		return err
	}
	purchases, err := a.cardEntries(r.Context(), owner, accounts)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, struct {
		Days       int                    `json:"days"`
		Expenses   []ledger.ExpectedEntry `json:"expenses"`
		Statements []ledger.StatementDue  `json:"statements"`
	}{
		ledger.UpcomingDays,
		ledger.Upcoming(today, transactions, recurring, accounts),
		ledger.UpcomingStatements(today, accounts, purchases),
	})
	return nil
}

// cardEntries reads what the statements of every credit card are made of.
func (a *api) cardEntries(
	ctx context.Context,
	owner ledger.OwnerID,
	accounts []ledger.AccountBalance,
) ([]ledger.Transaction, error) {
	var cards []uuid.UUID // nil on purpose: most people have none, and then nothing is read
	for index := range accounts {
		if accounts[index].HasStatements() {
			cards = append(cards, accounts[index].ID)
		}
	}
	if len(cards) == 0 {
		return nil, nil
	}
	first, last := ledger.CardsWindow(a.today())
	return a.store.AccountEntries(ctx, owner, cards, first, last)
}
