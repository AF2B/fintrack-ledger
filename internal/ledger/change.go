package ledger

import (
	"cmp"
	"slices"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// Changes compares the expenses of a month with the ones of the month before.
type Changes struct {
	Previous calendar.Month `json:"previous_month"`
	// Until is the last day that counts in this month, or nil when both count whole.
	// The month before counts until the same day.
	Until   *calendar.Date `json:"until"`
	Expense Change         `json:"expense"`
	// Categories are the ones whose total changed, the largest change first.
	Categories []CategoryChange `json:"categories"`
}

// Change is a total in a month and in the one before.
type Change struct {
	Total    money.Cents `json:"total_cents"`
	Previous money.Cents `json:"previous_cents"`
	// Difference is negative when the total got smaller.
	Difference money.Cents `json:"difference_cents"`
}

// CategoryChange is how the expenses of a category changed.
type CategoryChange struct {
	Change

	Category category.ID `json:"category"`
}

// CompareMonths tells how the expenses changed since the month before. In the month
// that is still going on, both count only until the day of today: a part of a month
// always looks cheaper than a whole one.
//
// Parameters:
//   - month: month being shown
//   - current: entries of the month
//   - previous: entries of the month before
//   - today: day that tells whether the month is still going on
func CompareMonths(
	month calendar.Month,
	current, previous []Transaction,
	today calendar.Date,
) Changes {
	changes := Changes{Previous: month.AddMonths(-1)}
	last, previousLast := month.Day(lastDay), changes.Previous.Day(lastDay)
	// On its last day the month is whole, even when the one before was longer.
	if month == today.Month() && today != last {
		last, previousLast = today, today.AddMonths(-1)
		changes.Until = &today
	}

	byCategory := make(map[category.ID]Change, defaultCategoryCapacity)
	for id, total := range expensesUntil(current, last) {
		byCategory[id] = Change{Total: total}
	}
	for id, total := range expensesUntil(previous, previousLast) {
		change := byCategory[id]
		change.Previous = total
		byCategory[id] = change
	}

	changes.Categories = make([]CategoryChange, 0, len(byCategory))
	for id, change := range byCategory {
		change.Difference = change.Total - change.Previous
		changes.Expense.Total += change.Total
		changes.Expense.Previous += change.Previous
		changes.Expense.Difference += change.Difference
		if change.Difference != 0 {
			changes.Categories = append(changes.Categories, CategoryChange{Category: id, Change: change})
		}
	}
	slices.SortFunc(changes.Categories, func(left, right CategoryChange) int {
		return cmp.Or(
			cmp.Compare(magnitude(right.Difference), magnitude(left.Difference)),
			cmp.Compare(left.Category.String(), right.Category.String()),
		)
	})
	return changes
}

func expensesUntil(transactions []Transaction, last calendar.Date) map[category.ID]money.Cents {
	totals := make(map[category.ID]money.Cents, defaultCategoryCapacity)
	for index := range transactions {
		entry := &transactions[index].Entry
		if entry.Direction == flow.Expense && entry.Date.Compare(last) <= 0 {
			totals[entry.Category] += entry.Amount
		}
	}
	return totals
}

func magnitude(amount money.Cents) money.Cents { return max(amount, -amount) }
