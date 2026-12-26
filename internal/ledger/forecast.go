package ledger

import (
	"cmp"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// ForecastMonths is how many months a forecast has, with the current one.
	ForecastMonths = 6
	// UpcomingDays is how many days ahead the upcoming expenses look, after today.
	UpcomingDays = 7
)

// Forecast is the balance that the next months end with when nothing else
// happens: only what is recorded or repeats every month counts.
type Forecast struct {
	Starting money.Cents     `json:"starting_cents"`
	Months   []ForecastMonth `json:"months"`
}

// ForecastMonth is one month of a forecast.
type ForecastMonth struct {
	Month       calendar.Month `json:"month"`
	Summary     Summary        `json:"summary"`
	Accumulated money.Cents    `json:"accumulated_cents"`
}

// ExpectedEntry is an entry that a month has, or is about to have.
type ExpectedEntry struct {
	Entry

	// Recorded is false when only the recurring entry exists, not yet the one of
	// the month.
	Recorded bool `json:"recorded"`
}

// NewForecast adds up the next months.
//
// Parameters:
//   - starting: balance of everything before the first month
//   - first: first month of the forecast
//   - transactions: every entry of the [ForecastMonths] months
//   - recurring: every recurring entry
func NewForecast(
	starting money.Cents,
	first calendar.Month,
	transactions []Transaction,
	recurring []Recurring,
) Forecast {
	byMonth := groupByMonth(transactions)
	return addUp(starting, first, ForecastMonths, func(month calendar.Month) []ExpectedEntry {
		return entriesOf(month, byMonth[month], recurring)
	})
}

// addUp accumulates the balance of consecutive months.
//
// Parameters:
//   - starting: balance of everything before the first month
//   - first: first month
//   - months: how many months
//   - entriesOf: everything that a month has
func addUp(
	starting money.Cents,
	first calendar.Month,
	months int,
	entriesOf func(month calendar.Month) []ExpectedEntry,
) Forecast {
	forecast := Forecast{Starting: starting, Months: make([]ForecastMonth, 0, months)}
	accumulated := starting
	for ahead := range months {
		month := first.AddMonths(ahead)
		summary := sumEntries(entriesOf(month))
		accumulated += summary.Balance
		forecast.Months = append(forecast.Months, ForecastMonth{
			Month: month, Summary: summary, Accumulated: accumulated,
		})
	}
	return forecast
}

// Upcoming lists the expenses from today until [UpcomingDays] later, by day. What
// goes to a credit card is left out: a person pays the statement, see
// [UpcomingStatements].
//
// Parameters:
//   - today: first day
//   - transactions: every entry of the months of these days
//   - recurring: every recurring entry
//   - accounts: every account of the owner
func Upcoming(
	today calendar.Date,
	transactions []Transaction,
	recurring []Recurring,
	accounts []AccountBalance,
) []ExpectedEntry {
	last := UpcomingEnd(today)
	byMonth := groupByMonth(transactions)
	cards := make(map[uuid.UUID]bool, len(accounts))
	for index := range accounts {
		cards[accounts[index].ID] = accounts[index].HasStatements()
	}
	expenses := make([]ExpectedEntry, 0, len(recurring))
	for month := today.Month(); month.Compare(last.Month()) <= 0; month = month.AddMonths(1) {
		for _, expense := range entriesOf(month, byMonth[month], recurring) {
			if expense.Direction == flow.Expense && !cards[expense.Account] &&
				expense.Date.Compare(today) >= 0 && expense.Date.Compare(last) <= 0 {
				expenses = append(expenses, expense)
			}
		}
	}
	slices.SortStableFunc(expenses, func(left, right ExpectedEntry) int { //nolint:gocritic // signature of slices
		return cmp.Or(left.Date.Compare(right.Date), cmp.Compare(left.Description, right.Description))
	})
	return expenses
}

// StatementDue is a closed statement that a person still has to pay.
type StatementDue struct {
	Account   uuid.UUID     `json:"account"`
	Name      string        `json:"name"`
	DueOn     calendar.Date `json:"due_on"`
	Remaining money.Cents   `json:"remaining_cents"`
	Overdue   bool          `json:"overdue"`
}

// UpcomingStatements lists the closed statements that still need a payment and are due
// until [UpcomingDays] after today, by day. An overdue one stays until it is paid or
// is too old for [Card.Statements]. What the card already owed when it was
// registered has no due day: only its statements tell it.
//
// Parameters:
//   - today: a statement due before it is overdue
//   - accounts: every account of the owner
//   - entries: every entry of the cards within [CardsWindow], in any order
func UpcomingStatements(
	today calendar.Date,
	accounts []AccountBalance,
	entries []Transaction,
) []StatementDue {
	byAccount := make(map[uuid.UUID][]Transaction, len(accounts))
	for index := range entries {
		account := entries[index].Account
		byAccount[account] = append(byAccount[account], entries[index])
	}
	last := UpcomingEnd(today)
	due := make([]StatementDue, 0, len(accounts))
	for index := range accounts {
		account := &accounts[index]
		if !account.HasStatements() {
			continue
		}
		opening := max(-account.Initial, 0)
		for _, statement := range account.Card.Statements(today, account.Position, byAccount[account.ID]) {
			remaining := statement.Remaining + max(statement.Carried-opening, 0)
			if remaining > 0 && statement.DueOn.Compare(last) <= 0 {
				due = append(due, StatementDue{
					Account: account.ID, Name: account.Name, DueOn: statement.DueOn,
					Remaining: remaining, Overdue: statement.DueOn.Compare(today) < 0,
				})
			}
		}
	}
	slices.SortStableFunc(due, func(left, right StatementDue) int {
		return cmp.Or(left.DueOn.Compare(right.DueOn), cmp.Compare(left.Name, right.Name))
	})
	return due
}

// UpcomingEnd is the last day that [Upcoming] looks at.
func UpcomingEnd(today calendar.Date) calendar.Date {
	return calendar.DateOf(today.Time().AddDate(0, 0, UpcomingDays))
}

func groupByMonth(transactions []Transaction) map[calendar.Month][]Transaction {
	byMonth := make(map[calendar.Month][]Transaction, ForecastMonths)
	for index := range transactions {
		month := transactions[index].Date.Month()
		byMonth[month] = append(byMonth[month], transactions[index])
	}
	return byMonth
}

// identityOf leaves only what tells whether a recurring entry was already
// recorded. Applying it does not compare the note, and [MayBeSameAccount] compares
// the account.
func identityOf(entry Entry) Entry { //nolint:gocritic // the copy is what it changes
	entry.Note = ""
	entry.Account = uuid.Nil
	return entry
}

// entriesOf returns what a month has, and what is missing from it.
func entriesOf(
	month calendar.Month,
	recorded []Transaction,
	recurring []Recurring,
) []ExpectedEntry {
	entries := make([]ExpectedEntry, 0, len(recorded)+len(recurring))
	for index := range recorded {
		entries = append(entries, ExpectedEntry{Entry: recorded[index].Entry, Recorded: true})
	}
	for _, missing := range missingFrom(month, recorded, recurring) {
		entries = append(entries, ExpectedEntry{Entry: *missing.In(month)})
	}
	return entries
}

// missingFrom returns the recurring entries that a month does not have yet. A closed
// month receives nothing else.
func missingFrom(
	month calendar.Month,
	recorded []Transaction,
	recurring []Recurring,
) []*Recurring {
	if slices.ContainsFunc(recorded, isArchived) {
		return nil
	}
	known := make(map[Entry][]uuid.UUID, len(recorded))
	for index := range recorded {
		identity := identityOf(recorded[index].Entry)
		known[identity] = append(known[identity], recorded[index].Account)
	}
	missing := make([]*Recurring, 0, len(recurring))
	for index := range recurring {
		entry := *recurring[index].In(month)
		exists := slices.ContainsFunc(known[identityOf(entry)], func(account uuid.UUID) bool {
			return MayBeSameAccount(account, entry.Account)
		})
		if !exists && recurring[index].isExpectedIn(month) {
			missing = append(missing, &recurring[index])
		}
	}
	return missing
}

// isExpectedIn tells whether the month is still to receive the entry. Once applied, what
// a person changed or deleted there stays that way.
func (r *Recurring) isExpectedIn(month calendar.Month) bool {
	hasStarted := r.First == nil || r.First.Compare(month) <= 0
	return hasStarted && !slices.Contains(r.Applied, month)
}

func sumEntries(entries []ExpectedEntry) Summary {
	var income, expense money.Cents
	for index := range entries {
		switch entries[index].Direction {
		case flow.Income:
			income += entries[index].Amount
		case flow.Expense:
			expense += entries[index].Amount
		}
	}
	return newSummary(income, expense)
}
