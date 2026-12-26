package ledger

import (
	"strings"

	"github.com/AF2B/fintrack-domain/flow"
)

// maxFound is how many entries a search lists. The totals count all of them.
const maxFound = 200

// Found is what a search finds in every month.
type Found struct {
	// Transactions are the latest entries, up to a limit, the newest first.
	Transactions []Transaction `json:"transactions"`
	// Count and Summary describe everything that was found, listed or not.
	Count   int     `json:"count"`
	Summary Summary `json:"summary"`
}

// Search collects the entries that match a filter, one at a time: the whole life of
// a person does not need to be in memory at once.
type Search struct {
	filter Filter
	folded string
	found  Found
}

// NewSearch starts a search.
func NewSearch(filter *Filter) *Search {
	return &Search{
		filter: *filter,
		folded: foldText(strings.TrimSpace(filter.Search)),
		found:  Found{Transactions: make([]Transaction, 0, maxFound)},
	}
}

// Visit adds an entry when it matches. The newest entries must come first.
func (s *Search) Visit(transaction *Transaction) {
	if !s.filter.accepts(&transaction.Entry, s.folded) {
		return
	}
	s.found.Count++
	switch transaction.Direction {
	case flow.Income:
		s.found.Summary.Income += transaction.Amount
	case flow.Expense:
		s.found.Summary.Expense += transaction.Amount
	}
	if len(s.found.Transactions) < maxFound {
		s.found.Transactions = append(s.found.Transactions, *transaction)
	}
}

// Found returns what the search found until now.
func (s *Search) Found() Found {
	found := s.found
	found.Summary = newSummary(found.Summary.Income, found.Summary.Expense)
	return found
}
