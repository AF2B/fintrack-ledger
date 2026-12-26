package ledger

import (
	"errors"
	"time"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	firstDay = 1
	lastDay  = 31
)

// anyMonth lets the rules of an entry apply to one that has no month yet.
var anyMonth = calendar.MonthOf(time.Unix(0, 0).UTC())

// RecurringInput is what a person writes about an entry that repeats monthly.
type RecurringInput struct {
	Description string         `json:"description"`
	Category    category.ID    `json:"category"`
	Direction   flow.Direction `json:"direction"`
	Amount      money.Cents    `json:"amount_cents"`
	Note        string         `json:"note"`
	// Account is the one of the entries it creates. The zero value is none.
	Account uuid.UUID `json:"account,omitzero"`
	// Day is the last one of the month when the month is shorter.
	Day int `json:"day"`
}

// Recurring is a stored entry that repeats monthly.
type Recurring struct {
	RecurringInput

	ID        uuid.UUID       `json:"id"`
	LastMonth *calendar.Month `json:"last_month"`
	// Applied is every month that received the entry, in order.
	Applied []calendar.Month `json:"applied_months"`
	// First is the month that a person decided to repeat from, or nil.
	First *calendar.Month `json:"first_month,omitempty"`
}

// Normalized returns a copy without surrounding spaces, or an error that joins
// one [FieldError] per invalid field.
func (r *RecurringInput) Normalized() (*RecurringInput, error) {
	entry, entryErr := r.In(anyMonth).Normalized()
	err := errors.Join(entryErr, check(r.Day >= firstDay && r.Day <= lastDay, "day"))
	if err != nil {
		return nil, err
	}
	normalized := *r
	normalized.Description = entry.Description
	normalized.Note = entry.Note
	return &normalized, nil
}

// SummarizeRecurring totals what every month has at least: each recurring entry comes
// once in it.
func SummarizeRecurring(recurring []Recurring) Summary {
	var income, expense money.Cents
	for index := range recurring {
		switch recurring[index].Direction {
		case flow.Income:
			income += recurring[index].Amount
		case flow.Expense:
			expense += recurring[index].Amount
		}
	}
	return newSummary(income, expense)
}

// HasStarted tells whether a month is not before the one that the entry repeats from.
func (r *Recurring) HasStarted(month calendar.Month) bool {
	return r.First == nil || r.First.Compare(month) <= 0
}

// In returns the entry that the recurring one creates in a month.
func (r *RecurringInput) In(month calendar.Month) *Entry {
	return &Entry{
		Description: r.Description,
		Category:    r.Category,
		Direction:   r.Direction,
		Amount:      r.Amount,
		Date:        month.Day(r.Day),
		Note:        r.Note,
		Account:     r.Account,
	}
}
