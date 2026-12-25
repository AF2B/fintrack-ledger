package ledger

import (
	"errors"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// pastStatements is what a person still checks after it closes.
	pastStatements = 2
	// futureStatements shows where the next installments fall.
	futureStatements = 3
	listedStatements = pastStatements + 1 + futureStatements
)

// Card tells when the statements of a credit card close and are due. A shorter
// month uses its last day.
type Card struct {
	ClosingDay int `json:"closing_day"`
	DueDay     int `json:"due_day"`
}

// Statement is what a credit card charges at once.
type Statement struct {
	// ClosesOn is the first day whose purchases go to the next statement.
	ClosesOn calendar.Date `json:"closes_on"`
	DueOn    calendar.Date `json:"due_on"`
	Count    int           `json:"count"`
	// Amount is negative when the refunds are larger than the purchases.
	Amount money.Cents `json:"amount_cents"`
	Closed bool        `json:"closed"`
}

// Statements lists the last closed statements, the open one and the next ones.
//
// Parameters:
//   - today: day that tells which statement is open
//   - entries: every entry of the card within [Card.Window], in any order
func (c *Card) Statements(today calendar.Date, entries []Transaction) []Statement {
	first := c.closing(today).AddMonths(-pastStatements)
	statements := make([]Statement, listedStatements)
	for index := range statements {
		month := first.AddMonths(index)
		closesOn := month.Day(c.ClosingDay)
		statements[index] = Statement{
			ClosesOn: closesOn,
			DueOn:    c.dueOn(month),
			Closed:   closesOn.Compare(today) <= 0,
		}
	}
	for index := range entries {
		place := first.Until(c.closing(entries[index].Date))
		if place < 0 || place >= len(statements) {
			continue
		}
		statements[place].Count++
		statements[place].Amount -= entries[index].signedAmount()
	}
	return statements
}

// Window returns the months that have every entry of [Card.Statements].
func (c *Card) Window(today calendar.Date) (first, last calendar.Month) {
	open := c.closing(today)
	// The oldest statement starts in the month before the one it closes in.
	return open.AddMonths(-pastStatements - 1), open.AddMonths(futureStatements)
}

func (c *Card) check() error {
	return errors.Join(
		check(c.ClosingDay >= firstDay && c.ClosingDay <= lastDay, "closing_day"),
		check(c.DueDay >= firstDay && c.DueDay <= lastDay, "due_day"),
	)
}

// closing returns the month in which the statement of a purchase closes. A
// purchase on the closing day goes to the next one.
func (c *Card) closing(day calendar.Date) calendar.Month {
	month := day.Month()
	if day.Compare(month.Day(c.ClosingDay)) >= 0 {
		return month.AddMonths(1)
	}
	return month
}

// dueOn returns when a statement is due: in the month it closes, or in the next
// one when the due day comes first.
func (c *Card) dueOn(closing calendar.Month) calendar.Date {
	if c.DueDay > c.ClosingDay {
		return closing.Day(c.DueDay)
	}
	return closing.AddMonths(1).Day(c.DueDay)
}
