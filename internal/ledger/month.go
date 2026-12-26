package ledger

import (
	"cmp"
	"slices"
	"strings"
	"unicode"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// dropped is how [strings.Map] takes a letter out.
	dropped = -1
	// defaultCategoryCapacity is how many categories most months fit in.
	defaultCategoryCapacity = 16
)

// Filter narrows the entries of a month. A zero field accepts everything.
type Filter struct {
	// Search is a part of the description or of the note.
	Search  string
	Tag     string
	Account uuid.UUID
	// WithoutAccount accepts only what is in no account.
	WithoutAccount bool
	Category       category.ID
	Direction      flow.Direction
	From           calendar.Date
	To             calendar.Date
}

// Summary totals a set of entries. Sums cannot overflow: see [money.MaxAmount].
type Summary struct {
	Income       money.Cents       `json:"income_cents"`
	Expense      money.Cents       `json:"expense_cents"`
	Balance      money.Cents       `json:"balance_cents"`
	SpendingRate money.BasisPoints `json:"spending_rate_bp"`
}

// CategoryTotal is how much one category took of the expenses.
type CategoryTotal struct {
	Category category.ID       `json:"category"`
	Total    money.Cents       `json:"total_cents"`
	Share    money.BasisPoints `json:"share_bp"`
}

// BalancePoint is the balance accumulated until the end of a day.
type BalancePoint struct {
	Date    calendar.Date `json:"date"`
	Balance money.Cents   `json:"balance_cents"`
}

// MonthView is everything a person sees about one month. The totals always
// describe the whole month, whatever the filter.
type MonthView struct {
	Month        calendar.Month  `json:"month"`
	Closed       bool            `json:"closed"`
	Transactions []Transaction   `json:"transactions"`
	Count        int             `json:"count"`
	Summary      Summary         `json:"summary"`
	Spending     []CategoryTotal `json:"spending"`
	Tags         []TagTotal      `json:"tags"`
	Balance      []BalancePoint  `json:"balance"`
}

// ViewMonth derives the view of a month.
//
// Parameters:
//   - month: month being shown
//   - transactions: every entry of the month, sorted by day
//   - filter: entries to list
func ViewMonth(
	month calendar.Month,
	transactions []Transaction,
	filter *Filter,
) MonthView {
	return MonthView{
		Month:        month,
		Transactions: filter.apply(transactions),
		Closed:       slices.ContainsFunc(transactions, isArchived),
		Count:        len(transactions),
		Summary:      Summarize(transactions),
		Spending:     spendingByCategory(transactions),
		Tags:         totalTags(transactions),
		Balance:      runningBalance(transactions),
	}
}

// isArchived is only asked of the entries of a month: a month that is not empty
// is closed as a whole.
func isArchived(transaction Transaction) bool { return transaction.Archived } //nolint:gocritic // signature of slices

func (f *Filter) apply(transactions []Transaction) []Transaction {
	search := foldText(strings.TrimSpace(f.Search))
	matches := make([]Transaction, 0, len(transactions))
	for index := range transactions {
		if f.accepts(&transactions[index].Entry, search) {
			matches = append(matches, transactions[index])
		}
	}
	return matches
}

func (f *Filter) accepts(entry *Entry, search string) bool {
	return hasText(entry, search) &&
		(f.Category == category.ID{} || f.Category == entry.Category) &&
		(f.Tag == "" || containsTag(entry.Tags(), f.Tag)) &&
		(f.Account == uuid.Nil || f.Account == entry.Account) &&
		(!f.WithoutAccount || entry.Account == uuid.Nil) &&
		(f.Direction == 0 || f.Direction == entry.Direction) &&
		(f.From.IsZero() || entry.Date.Compare(f.From) >= 0) &&
		(f.To.IsZero() || entry.Date.Compare(f.To) <= 0)
}

// hasText looks for a text, already folded, in what a person writes about an entry.
func hasText(entry *Entry, search string) bool {
	return search == "" ||
		strings.Contains(foldText(entry.Description), search) ||
		strings.Contains(foldText(entry.Note), search)
}

// foldText writes a text as people type it in a hurry: in lower case and without
// accents, so that "farmacia" finds "Farmácia".
func foldText(text string) string {
	return strings.Map(foldLetter, strings.ToLower(text))
}

// foldLetter takes the accent out of a letter of Portuguese or of the languages
// around it. Some systems write the accent as a mark after the letter.
func foldLetter(letter rune) rune {
	switch letter {
	case 'á', 'à', 'â', 'ã', 'ä':
		return 'a'
	case 'é', 'è', 'ê', 'ë':
		return 'e'
	case 'í', 'ì', 'î', 'ï':
		return 'i'
	case 'ó', 'ò', 'ô', 'õ', 'ö':
		return 'o'
	case 'ú', 'ù', 'û', 'ü':
		return 'u'
	case 'ç':
		return 'c'
	case 'ñ':
		return 'n'
	}
	if unicode.Is(unicode.Mn, letter) {
		return dropped
	}
	return letter
}

// Summarize totals a set of entries.
func Summarize(transactions []Transaction) Summary {
	var income, expense money.Cents
	for index := range transactions {
		switch transactions[index].Direction {
		case flow.Income:
			income += transactions[index].Amount
		case flow.Expense:
			expense += transactions[index].Amount
		}
	}
	return newSummary(income, expense)
}

func newSummary(income, expense money.Cents) Summary {
	return Summary{
		Income:       income,
		Expense:      expense,
		Balance:      income - expense,
		SpendingRate: money.Share(expense, income),
	}
}

func spendingByCategory(transactions []Transaction) []CategoryTotal {
	totals := make(map[category.ID]money.Cents, defaultCategoryCapacity)
	for index := range transactions {
		if transactions[index].Direction == flow.Expense {
			totals[transactions[index].Category] += transactions[index].Amount
		}
	}
	return rankCategories(totals)
}

// rankCategories sorts by total, then by category, so that the order is stable.
func rankCategories(totals map[category.ID]money.Cents) []CategoryTotal {
	var whole money.Cents
	for _, total := range totals {
		whole += total
	}
	ranking := make([]CategoryTotal, 0, len(totals))
	for id, total := range totals {
		ranking = append(ranking, CategoryTotal{
			Category: id,
			Total:    total,
			Share:    money.Share(total, whole),
		})
	}
	slices.SortFunc(ranking, func(left, right CategoryTotal) int {
		return cmp.Or(
			cmp.Compare(right.Total, left.Total),
			cmp.Compare(left.Category.String(), right.Category.String()),
		)
	})
	return ranking
}

// runningBalance returns one point per day that has entries.
func runningBalance(transactions []Transaction) []BalancePoint {
	points := make([]BalancePoint, 0, len(transactions))
	var balance money.Cents
	for index := range transactions {
		balance += transactions[index].signedAmount()
		if last := len(points) - 1; last >= 0 && points[last].Date == transactions[index].Date {
			points[last].Balance = balance
			continue
		}
		points = append(points, BalancePoint{Date: transactions[index].Date, Balance: balance})
	}
	return points
}

// signedAmount is positive for income and negative for an expense.
func (e *Entry) signedAmount() money.Cents {
	switch e.Direction {
	case flow.Income:
		return e.Amount
	case flow.Expense:
		return -e.Amount
	}
	return 0
}
