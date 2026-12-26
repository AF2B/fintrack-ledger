package ledger

import (
	"errors"
	"fmt"
	"maps"
	"slices"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// Stored code of every origin: the single source of each one.
const (
	originClosing = "fechamento"
	originImport  = "importacao"
	originInvalid = "invalid"
)

const monthsOfYear = 12

// Errors about months that are closed, or should be.
var (
	ErrMonthClosed   = errors.New("the month is closed")
	ErrNothingToSave = errors.New("the month has no entries")
	ErrUnknownOrigin = errors.New("unknown archive origin")
)

// Origin is the closed set of ways an archive is born.
type Origin uint8

// Every origin. The zero value is invalid on purpose.
const (
	Closing Origin = iota + 1
	Import
)

// ParseOrigin reads the stored code of an origin. The error is
// [ErrUnknownOrigin].
func ParseOrigin(code string) (Origin, error) {
	switch code {
	case originClosing:
		return Closing, nil
	case originImport:
		return Import, nil
	default:
		return 0, fmt.Errorf("%w: %q", ErrUnknownOrigin, code)
	}
}

// String returns the stored code of the origin.
func (o Origin) String() string {
	switch o {
	case Closing:
		return originClosing
	case Import:
		return originImport
	}
	return originInvalid
}

// MarshalText writes the origin as [Origin.String] does.
func (o Origin) MarshalText() ([]byte, error) { return []byte(o.String()), nil }

// UnmarshalText reads the origin as [ParseOrigin] does.
func (o *Origin) UnmarshalText(text []byte) error {
	parsed, err := ParseOrigin(string(text))
	if err != nil {
		return err
	}
	*o = parsed
	return nil
}

// Archive is a closed month or an imported file.
type Archive struct {
	ID           uuid.UUID       `json:"id"`
	Name         string          `json:"name"`
	Origin       Origin          `json:"origin"`
	Month        *calendar.Month `json:"month"`
	RegisteredOn calendar.Date   `json:"registered_on"`
}

// ImportedFile is a file whose entries become history.
type ImportedFile struct {
	Name    string
	Entries []Entry
}

// ClosingName is the name of the archive of a closed month. It is also the name
// of the file a person exports, so the same month is never archived twice.
func ClosingName(month calendar.Month) string {
	return month.String() + ".xlsx"
}

// ArchivedTotal sums the entries of an archive that share month, category and
// direction.
type ArchivedTotal struct {
	ArchiveID uuid.UUID
	Month     calendar.Month
	Category  category.ID
	Direction flow.Direction
	Amount    money.Cents
	Count     int
}

// History compares everything a person archived.
type History struct {
	Archives []ArchiveView   `json:"archives"`
	Months   []MonthHistory  `json:"months"`
	Years    []YearHistory   `json:"years"`
	Summary  Summary         `json:"summary"`
	Spending []CategoryTotal `json:"spending"`
	Count    int             `json:"count"`
}

// ArchiveView is an archive with its totals.
type ArchiveView struct {
	Archive

	Summary Summary `json:"summary"`
	Count   int     `json:"count"`
}

// MonthHistory is one month of the comparison.
type MonthHistory struct {
	Month       calendar.Month  `json:"month"`
	Summary     Summary         `json:"summary"`
	Spending    []CategoryTotal `json:"spending"`
	Accumulated money.Cents     `json:"accumulated_cents"`
}

// YearHistory is one year of the comparison.
type YearHistory struct {
	Year int `json:"year"`
	// MonthCount is how many months of the year are in the history: a year with
	// fewer of them does not compare with a whole one by the totals.
	MonthCount     int         `json:"month_count"`
	Summary        Summary     `json:"summary"`
	MonthlyIncome  money.Cents `json:"monthly_income_cents"`
	MonthlyExpense money.Cents `json:"monthly_expense_cents"`
}

// ViewHistory derives the comparison of every archive.
//
// Parameters:
//   - archives: every archive of the owner, in the order to show
//   - totals: totals of the entries of these archives, in any order
func ViewHistory(archives []Archive, totals []ArchivedTotal) History {
	byArchive := make(map[uuid.UUID]tally, len(archives))
	byMonth := make(map[calendar.Month]*spendingTally, len(archives))
	whole := newSpendingTally()
	for index := range totals {
		total := &totals[index]
		whole.add(total)
		archived := byArchive[total.ArchiveID]
		archived.add(total)
		byArchive[total.ArchiveID] = archived
		month, exists := byMonth[total.Month]
		if !exists {
			month = newSpendingTally()
			byMonth[total.Month] = month
		}
		month.add(total)
	}

	history := History{
		Archives: make([]ArchiveView, 0, len(archives)),
		Months:   make([]MonthHistory, 0, len(byMonth)),
		Summary:  whole.summary(),
		Spending: rankCategories(whole.spending),
		Count:    whole.count,
	}
	for _, archive := range archives {
		counted := byArchive[archive.ID]
		history.Archives = append(history.Archives, ArchiveView{
			Archive: archive, Summary: counted.summary(), Count: counted.count,
		})
	}
	var accumulated money.Cents
	for _, month := range slices.SortedFunc(maps.Keys(byMonth), calendar.Month.Compare) {
		summary := byMonth[month].summary()
		accumulated += summary.Balance
		history.Months = append(history.Months, MonthHistory{
			Month:       month,
			Summary:     summary,
			Spending:    rankCategories(byMonth[month].spending),
			Accumulated: accumulated,
		})
	}
	history.Years = compareYears(history.Months)
	return history
}

// compareYears adds up the months of each year.
//
// Parameters:
//   - months: every month of the history, in order
func compareYears(months []MonthHistory) []YearHistory {
	years := make([]YearHistory, 0, len(months)/monthsOfYear+1)
	for index := range months {
		year := months[index].Month.Year()
		if last := len(years) - 1; last < 0 || years[last].Year != year {
			years = append(years, YearHistory{Year: year})
		}
		current := &years[len(years)-1]
		current.MonthCount++
		current.Summary.Income += months[index].Summary.Income
		current.Summary.Expense += months[index].Summary.Expense
	}
	for index := range years {
		year := &years[index]
		year.Summary = newSummary(year.Summary.Income, year.Summary.Expense)
		// Rounded down to the cent: an average never adds up to a total.
		year.MonthlyIncome = year.Summary.Income / money.Cents(year.MonthCount)
		year.MonthlyExpense = year.Summary.Expense / money.Cents(year.MonthCount)
	}
	return years
}

// tally accumulates totals.
type tally struct {
	income, expense money.Cents
	count           int
}

func (t *tally) add(total *ArchivedTotal) {
	t.count += total.Count
	switch total.Direction {
	case flow.Income:
		t.income += total.Amount
	case flow.Expense:
		t.expense += total.Amount
	}
}

func (t *tally) summary() Summary { return newSummary(t.income, t.expense) }

// spendingTally is a tally that also splits the expenses by category.
type spendingTally struct {
	tally

	spending map[category.ID]money.Cents
}

func newSpendingTally() *spendingTally {
	return &spendingTally{spending: make(map[category.ID]money.Cents, defaultCategoryCapacity)}
}

func (t *spendingTally) add(total *ArchivedTotal) {
	t.tally.add(total)
	if total.Direction == flow.Expense {
		t.spending[total.Category] += total.Amount
	}
}
