package ledger

import (
	"errors"
	"slices"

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
	// Remaining is what a closed statement still needs, and zero for the others.
	// What the card receives pays the oldest statement first.
	Remaining money.Cents `json:"remaining_cents"`
	// Scheduled is what a payment of the next days covers. Remaining does not have
	// it, so that nobody pays the same statement twice.
	Scheduled money.Cents `json:"scheduled_cents"`
	// Carried is what is still owed from before the first statement of the list,
	// which has it: a payment covers it before anything else.
	Carried money.Cents `json:"carried_cents"`
	// Payable is what settles the statement: Remaining and Carried together.
	Payable money.Cents `json:"payable_cents"`
}

// Statements lists the last closed statements, the open one and the next ones.
//
// Parameters:
//   - today: day that tells which statement is open
//   - position: what the card has today, negative when it is owed, and what it is
//     about to receive
//   - entries: every entry of the card within [Card.Window], in any order
func (c *Card) Statements(
	today calendar.Date,
	position Position,
	entries []Transaction,
) []Statement {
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
	var open money.Cents // only what the balance of today already has
	for index := range entries {
		place := first.Until(c.closing(entries[index].Date))
		if place < 0 || place >= len(statements) {
			continue
		}
		amount := -entries[index].signedAmount()
		statements[place].Count++
		statements[place].Amount += amount
		if place == pastStatements && entries[index].Date.Compare(today) <= 0 {
			open += amount
		}
	}
	shareDebt(-position.Balance-open, position.Scheduled, statements[:pastStatements])
	return statements
}

// StatementEntries returns what is in the statement that closes on a day, the newest
// first and up to a limit, with the totals of all of it.
//
// Parameters:
//   - closesOn: the ClosesOn of a [Statement]
//   - entries: every entry of the card in the month of that day and in the one before,
//     sorted by day
//
// The error is [ErrNotFound] when the card closes no statement on that day.
func (c *Card) StatementEntries(closesOn calendar.Date, entries []Transaction) (Found, error) {
	month := closesOn.Month()
	if closesOn != month.Day(c.ClosingDay) {
		return Found{}, ErrNotFound
	}
	search := NewSearch(&Filter{})
	for index := range slices.Backward(entries) {
		if c.closing(entries[index].Date) == month {
			search.Visit(&entries[index])
		}
	}
	return search.Found(), nil
}

// shareDebt splits what is owed among the closed statements, from the newest to
// the oldest: the oldest is the first one that a payment covers. What does not fit
// in any of them is older than all.
//
// Parameters:
//   - debt: what is owed today
//   - scheduled: payments of the next days
//   - closed: statements to fill, from the oldest to the newest, at least one
func shareDebt(
	debt money.Cents,
	scheduled money.Cents,
	closed []Statement,
) {
	for index := range slices.Backward(closed) {
		statement := &closed[index]
		amount := max(statement.Amount, 0)
		statement.Remaining = min(max(debt-scheduled, 0), amount)
		statement.Scheduled = min(max(debt, 0), amount) - statement.Remaining
		statement.Payable = statement.Remaining
		debt -= statement.Amount
	}
	closed[0].Carried = max(debt-scheduled, 0)
	closed[0].Payable += closed[0].Carried
}

// Window returns the months that have every entry of [Card.Statements].
func (c *Card) Window(today calendar.Date) (first, last calendar.Month) {
	return windowOf(c.closing(today))
}

// CardsWindow returns the months that have every entry of the statements of any
// card: the open one closes in this month or in the next one.
func CardsWindow(today calendar.Date) (first, last calendar.Month) {
	first, _ = windowOf(today.Month())
	_, last = windowOf(today.Month().AddMonths(1))
	return first, last
}

func windowOf(open calendar.Month) (first, last calendar.Month) {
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
