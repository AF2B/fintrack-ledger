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

// ViewHistory derives the comparison of every archive.
//
// Parameters:
//   - archives: every archive of the owner, in the order to show
//   - totals: totals of the entries of these archives, in any order
func ViewHistory(archives []Archive, totals []ArchivedTotal) History {
	byArchive := make(map[uuid.UUID]*tally, len(archives))
	byMonth := make(map[calendar.Month]*tally, len(archives))
	whole := newTally()
	for index := range totals {
		whole.add(&totals[index])
		tallyOf(byArchive, totals[index].ArchiveID).add(&totals[index])
		tallyOf(byMonth, totals[index].Month).add(&totals[index])
	}

	history := History{
		Archives: make([]ArchiveView, 0, len(archives)),
		Months:   make([]MonthHistory, 0, len(byMonth)),
		Summary:  whole.summary(),
		Spending: rankCategories(whole.spending),
		Count:    whole.count,
	}
	for _, archive := range archives {
		counted := tallyOf(byArchive, archive.ID)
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
	return history
}

// tally accumulates totals.
type tally struct {
	income, expense money.Cents
	spending        map[category.ID]money.Cents
	count           int
}

func newTally() *tally {
	return &tally{spending: make(map[category.ID]money.Cents, len(category.Builtins()))}
}

func tallyOf[K comparable](tallies map[K]*tally, key K) *tally {
	if _, exists := tallies[key]; !exists {
		tallies[key] = newTally()
	}
	return tallies[key]
}

func (t *tally) add(total *ArchivedTotal) {
	t.count += total.Count
	switch total.Direction {
	case flow.Income:
		t.income += total.Amount
	case flow.Expense:
		t.expense += total.Amount
		t.spending[total.Category] += total.Amount
	}
}

func (t *tally) summary() Summary { return newSummary(t.income, t.expense) }
