package ledger

import (
	"errors"
	"fmt"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// LivingMonths is how many months before the current one tell what a person usually
// spends.
const LivingMonths = 3

// Simulation compares what goes on with what would happen.
type Simulation struct {
	// Living is what each month has besides installments and recurring entries.
	Living  money.Cents   `json:"living_cents"`
	Current Outlook       `json:"current"`
	Changed Outlook       `json:"changed"`
	Cards   []CardOutlook `json:"cards"`
}

// Outlook is the balance of the next months, and what it says.
type Outlook struct {
	Forecast

	// Average is what is left of each month, rounded down to the cent.
	Average money.Cents `json:"average_cents"`
	// Lowest is the smallest balance that a month ends with.
	Lowest money.Cents `json:"lowest_cents"`
	// Negative is the first month that ends below zero, or nil.
	Negative *calendar.Month `json:"negative_month"`
}

// CardOutlook is a statement that the purchases of a scenario make larger.
type CardOutlook struct {
	Account uuid.UUID     `json:"account"`
	Name    string        `json:"name"`
	DueOn   calendar.Date `json:"due_on"`
	Current money.Cents   `json:"current_cents"`
	Changed money.Cents   `json:"changed_cents"`
}

// Known is what a simulation starts from.
type Known struct {
	// Starting is the balance of everything before the current month.
	Starting money.Cents
	// Transactions are the entries of the simulated months.
	Transactions []Transaction
	Recurring    []Recurring
	// Living is what each month spent besides installments and recurring entries,
	// from [LivingMonths] before the current one.
	Living map[calendar.Month]money.Cents
	// Accounts has the removed ones too.
	Accounts []AccountBalance
	// CardEntries are the entries of the cards within [CardsWindow].
	CardEntries []Transaction
}

// Simulate compares the next months as they are with the ones of a scenario.
//
// Parameters:
//   - today: first month of the simulation
//   - known: what the owner has
//   - scenario: already checked, see [Scenario.Check]
//
// The error joins one [FieldError] per change that no longer applies, such as
// "recurring[0]": the owner does not have what it refers to, or the plan that it settles
// has no installment ahead.
func Simulate(
	today calendar.Date,
	known *Known,
	scenario *Scenario,
) (Simulation, error) {
	if err := known.checkLinks(scenario, today.Month()); err != nil {
		return Simulation{}, err
	}
	bought, err := scenario.bought()
	if err != nil {
		return Simulation{}, fmt.Errorf("split purchases: %w", err)
	}
	living := UsualLiving(known.Living, today.Month())
	if scenario.Living != nil {
		living = *scenario.Living
	}
	unchanged := &Scenario{Months: scenario.Months}
	return Simulation{
		Living:  living,
		Current: known.outlook(today, unchanged, nil, living),
		Changed: known.outlook(today, scenario, bought, living),
		Cards:   known.cardOutlooks(today, bought),
	}, nil
}

// UsualLiving is the average of what a person spent in the last [LivingMonths], besides
// installments and recurring entries. The months before their first one do not count.
//
// Parameters:
//   - spent: what each month spent
//   - current: the month that is going on, which does not count
func UsualLiving(spent map[calendar.Month]money.Cents, current calendar.Month) money.Cents {
	var (
		sum    money.Cents
		months money.Cents
	)
	for before := range LivingMonths {
		amount := spent[current.AddMonths(before-LivingMonths)]
		if amount == 0 && months == 0 {
			continue
		}
		sum += amount
		months++
	}
	if months == 0 {
		return 0
	}
	return sum / months
}

// checkLinks joins one [FieldError] per change that refers to something the owner does
// not have, or that settles a plan without installments ahead.
func (k *Known) checkLinks(scenario *Scenario, current calendar.Month) error {
	return errors.Join(
		checkItems("purchases", scenario.Purchases, func(item *Purchase) bool {
			return item.Account == uuid.Nil || slices.ContainsFunc(k.Accounts, func(account AccountBalance) bool {
				return account.ID == item.Account
			})
		}),
		checkItems("recurring", scenario.Recurring, func(item *RecurringChange) bool {
			return slices.ContainsFunc(k.Recurring, func(known Recurring) bool { //nolint:gocritic // signature of slices
				return known.ID == item.ID
			})
		}),
		checkItems("settlements", scenario.Settlements, func(item *PlanSettlement) bool {
			return slices.ContainsFunc(k.Transactions, func(entry Transaction) bool { //nolint:gocritic // signature of slices
				return item.pays(&entry, current)
			})
		}),
	)
}

// outlook adds up the months of a scenario.
func (k *Known) outlook(
	today calendar.Date,
	scenario *Scenario,
	bought []Entry,
	living money.Cents,
) Outlook {
	byMonth := groupByMonth(k.Transactions)
	forecast := addUp(k.Starting, today.Month(), scenario.Months, func(month calendar.Month) []ExpectedEntry {
		entries := k.entriesOf(month, today, byMonth[month], scenario)
		for index := range bought {
			if bought[index].Date.Month() == month {
				entries = append(entries, ExpectedEntry{Entry: bought[index]})
			}
		}
		if slices.ContainsFunc(byMonth[month], isArchived) {
			return entries // a closed month spends nothing else
		}
		left := living
		if month == today.Month() {
			left = max(living-k.Living[month], 0)
		}
		return append(entries, expected(flow.Expense, left))
	})
	return newOutlook(forecast)
}

// entriesOf returns what a month has in a scenario, without its purchases.
func (k *Known) entriesOf(
	month calendar.Month,
	today calendar.Date,
	recorded []Transaction,
	scenario *Scenario,
) []ExpectedEntry {
	entries := make([]ExpectedEntry, 0, len(recorded)+len(k.Recurring))
	for index := range recorded {
		if !scenario.settles(&recorded[index], today.Month()) {
			entries = append(entries, ExpectedEntry{Entry: recorded[index].Entry, Recorded: true})
		}
	}
	for _, missing := range missingFrom(month, recorded, k.Recurring) {
		entry := *missing.In(month)
		if change := scenario.changeOf(missing.ID, month); change != nil {
			entry.Amount = change.Amount
		}
		entries = append(entries, ExpectedEntry{Entry: entry})
	}
	for index := range scenario.Monthly {
		if monthly := &scenario.Monthly[index]; monthly.isIn(month) {
			entries = append(entries, expected(monthly.Direction, monthly.Amount))
		}
	}
	if month == today.Month() {
		for _, settlement := range scenario.Settlements {
			entries = append(entries, expected(k.directionOf(&settlement, month), settlement.Amount))
		}
	}
	return entries
}

// directionOf tells whether the plan is to pay or to receive.
func (k *Known) directionOf(settlement *PlanSettlement, current calendar.Month) flow.Direction {
	for index := range k.Transactions {
		if settlement.pays(&k.Transactions[index], current) {
			return k.Transactions[index].Direction
		}
	}
	return flow.Expense
}

func expected(direction flow.Direction, amount money.Cents) ExpectedEntry {
	return ExpectedEntry{Direction: direction, Amount: amount}
}

func newOutlook(forecast Forecast) Outlook {
	last := forecast.Months[len(forecast.Months)-1]
	outlook := Outlook{
		Forecast: forecast,
		Average:  floorDivide(last.Accumulated-forecast.Starting, len(forecast.Months)),
		Lowest:   forecast.Months[0].Accumulated,
	}
	for index := range forecast.Months {
		month := &forecast.Months[index]
		outlook.Lowest = min(outlook.Lowest, month.Accumulated)
		if outlook.Negative == nil && month.Accumulated < 0 {
			outlook.Negative = &month.Month
		}
	}
	return outlook
}

// floorDivide never says that more is left than there is.
func floorDivide(amount money.Cents, parts int) money.Cents {
	quotient, rest := amount/money.Cents(parts), amount%money.Cents(parts)
	if rest < 0 {
		quotient--
	}
	return quotient
}

// cardOutlooks lists the statements that receive a purchase, by card and day.
func (k *Known) cardOutlooks(today calendar.Date, bought []Entry) []CardOutlook {
	purchases := make([]Transaction, len(bought))
	for index := range bought {
		purchases[index].Entry = bought[index]
	}
	outlooks := make([]CardOutlook, 0, len(bought))
	for index := range k.Accounts {
		account := &k.Accounts[index]
		if !account.HasStatements() {
			continue
		}
		isOther := func(entry Transaction) bool { return entry.Account != account.ID } //nolint:gocritic // signature of slices
		added := slices.DeleteFunc(slices.Clone(purchases), isOther)
		recorded := slices.DeleteFunc(slices.Clone(k.CardEntries), isOther)
		before := account.Card.Statements(today, account.Position, recorded)
		extra := account.Card.Statements(today, account.Position, added)
		for place := range before {
			if extra[place].Count > 0 {
				outlooks = append(outlooks, CardOutlook{
					Account: account.ID, Name: account.Name, DueOn: before[place].DueOn,
					Current: before[place].Amount, Changed: before[place].Amount + extra[place].Amount,
				})
			}
		}
	}
	return outlooks
}
