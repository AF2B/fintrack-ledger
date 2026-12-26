package ledger

import (
	"errors"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// MaxSimulatedMonths is how far ahead a simulation goes, with the current month.
	MaxSimulatedMonths = 24
	// maxChanges is how many changes of each kind a scenario has.
	maxChanges = 20
)

// Scenario is what a person thinks about doing. Without any change it is what
// already goes on.
type Scenario struct {
	// Months is how many months to look at, with the current one.
	Months int `json:"months"`
	// Living is what the person spends in a month besides installments and recurring
	// entries, or nil for [UsualLiving].
	Living      *money.Cents      `json:"living_cents"`
	Purchases   []Purchase        `json:"purchases"`
	Monthly     []MonthlyFlow     `json:"monthly"`
	Recurring   []RecurringChange `json:"recurring"`
	Settlements []PlanSettlement  `json:"settlements"`
}

// Purchase is something to buy, at once or in monthly installments.
type Purchase struct {
	Amount       money.Cents   `json:"amount_cents"`
	Installments int           `json:"installments"`
	Date         calendar.Date `json:"date"`
	// Account pays for it. The zero value is none.
	Account uuid.UUID `json:"account,omitzero"`
}

// MonthlyFlow is money that starts to come in or to go out every month.
type MonthlyFlow struct {
	Direction flow.Direction `json:"direction"`
	Amount    money.Cents    `json:"amount_cents"`
	From      calendar.Month `json:"from"`
	// Until is the last month, or nil when it never ends.
	Until *calendar.Month `json:"until"`
}

// RecurringChange gives another amount to a recurring entry. The months that already
// received the entry stay as they are.
type RecurringChange struct {
	ID uuid.UUID `json:"id"`
	// Amount is zero when the entry ends.
	Amount money.Cents    `json:"amount_cents"`
	From   calendar.Month `json:"from"`
}

// PlanSettlement pays, or receives, today what is left of an installment plan.
type PlanSettlement struct {
	PlanID uuid.UUID `json:"plan_id"`
	// Amount is what is asked for it, which may have a discount.
	Amount money.Cents `json:"amount_cents"`
}

// Check returns an error that joins one [FieldError] per invalid item, such as
// "purchases[1]".
//
// Parameters:
//   - today: nothing is bought before it
func (s *Scenario) Check(today calendar.Date) error {
	return errors.Join(
		check(s.Months >= 1 && s.Months <= MaxSimulatedMonths, "months"),
		check(s.Living == nil || (*s.Living >= 0 && *s.Living <= money.MaxAmount), "living_cents"),
		check(len(s.Purchases) <= maxChanges, "purchases"),
		check(len(s.Monthly) <= maxChanges, "monthly"),
		check(len(s.Recurring) <= maxChanges, "recurring"),
		check(len(s.Settlements) <= maxChanges, "settlements"),
		checkItems("purchases", s.Purchases, func(item *Purchase) bool {
			_, err := item.entries()
			return err == nil && item.Date.Compare(today) >= 0
		}),
		checkItems("monthly", s.Monthly, (*MonthlyFlow).isValid),
		checkItems("recurring", s.Recurring, func(item *RecurringChange) bool {
			return item.Amount >= 0 && item.Amount <= money.MaxAmount && !item.From.IsZero()
		}),
		checkItems("settlements", s.Settlements, func(item *PlanSettlement) bool {
			return checkAmount("", item.Amount) == nil
		}),
	)
}

func (m *MonthlyFlow) isValid() bool {
	return m.Direction != 0 && checkAmount("", m.Amount) == nil && !m.From.IsZero() &&
		(m.Until == nil || m.Until.Compare(m.From) >= 0)
}

func (m *MonthlyFlow) isIn(month calendar.Month) bool {
	return m.From.Compare(month) <= 0 && (m.Until == nil || m.Until.Compare(month) >= 0)
}

// entries returns what the purchase puts in each month.
func (p *Purchase) entries() ([]Entry, error) {
	entry := Entry{Direction: flow.Expense, Amount: p.Amount, Date: p.Date, Account: p.Account}
	if err := checkAmount("amount_cents", p.Amount); err != nil {
		return nil, err
	}
	if p.Installments == 1 {
		return []Entry{entry}, nil
	}
	return entry.Installments(p.Installments)
}

// bought returns everything that the purchases put in each month.
func (s *Scenario) bought() ([]Entry, error) {
	bought := make([]Entry, 0, len(s.Purchases)*MinInstallments)
	for index := range s.Purchases {
		entries, err := s.Purchases[index].entries()
		if err != nil {
			return nil, err
		}
		bought = append(bought, entries...)
	}
	return bought, nil
}

// changeOf returns the last change of a recurring entry that already started in a
// month, or nil.
func (s *Scenario) changeOf(id uuid.UUID, month calendar.Month) *RecurringChange {
	var latest *RecurringChange
	for index := range s.Recurring {
		change := &s.Recurring[index]
		if change.ID == id && change.From.Compare(month) <= 0 &&
			(latest == nil || change.From.Compare(latest.From) >= 0) {
			latest = change
		}
	}
	return latest
}

// settles tells whether one of the settlements pays an entry.
func (s *Scenario) settles(entry *Transaction, current calendar.Month) bool {
	return slices.ContainsFunc(s.Settlements, func(item PlanSettlement) bool {
		return item.pays(entry, current)
	})
}

// pays tells whether an entry is an installment ahead of the plan. The one of the
// current month is paid on its own, as in [Settle].
func (p *PlanSettlement) pays(entry *Transaction, current calendar.Month) bool {
	return !entry.Archived && entry.Installment != nil && entry.Installment.PlanID == p.PlanID &&
		entry.Date.Month().Compare(current) > 0
}
