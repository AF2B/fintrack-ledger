package ledger

import (
	"cmp"
	"slices"
	"strings"
	"unicode"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
)

// maxKeywordWords is how many words the longest of the keywords has.
const maxKeywordWords = 3

// CategoryUse is how often a person gave a category to a description.
type CategoryUse struct {
	Description string
	Direction   flow.Direction
	Category    category.ID
	Count       int
	Last        calendar.Date
}

// Suggestions finds the category of an entry by its description. What the person
// did before wins over what a word usually means.
type Suggestions struct {
	learned map[suggestionKey]category.ID
	// inUse holds the categories that a new entry may have. A built-in one that
	// the person replaced leads to the one that took its place.
	inUse map[category.ID]category.ID
}

type suggestionKey struct {
	merchant  string
	direction flow.Direction
}

// NewSuggestions learns from the entries that a person already has.
//
// Parameters:
//   - uses: every pair of description and category in use, in any order
//   - categories: every category of the person, the removed ones included
func NewSuggestions(uses []CategoryUse, categories []Category) *Suggestions {
	suggestions := &Suggestions{
		learned: make(map[suggestionKey]category.ID, len(uses)),
		inUse:   replacements(categories),
	}
	for key, best := range bestUses(uses, suggestions.inUse) {
		suggestions.learned[key] = best.category
	}
	return suggestions
}

// categoryUse is how often a person gave one category to a store.
type categoryUse struct {
	category category.ID
	count    int
	last     calendar.Date
}

// bestUses returns the category that each store has most often, and the latest one
// when two are as common. The many descriptions of a store count together.
func bestUses(
	uses []CategoryUse,
	inUse map[category.ID]category.ID,
) map[suggestionKey]categoryUse {
	byStore := make(map[suggestionKey][]categoryUse, len(uses))
	for index := range uses {
		use := &uses[index]
		key := suggestionKey{merchantOf(use.Description), use.Direction}
		current, isInUse := inUse[use.Category]
		if !isInUse || key.merchant == "" {
			continue
		}
		byStore[key] = addUse(byStore[key], categoryUse{current, use.Count, use.Last})
	}
	best := make(map[suggestionKey]categoryUse, len(byStore))
	for key, candidates := range byStore {
		best[key] = slices.MaxFunc(candidates, func(left, right categoryUse) int {
			return cmp.Or(
				cmp.Compare(left.count, right.count),
				left.last.Compare(right.last),
				cmp.Compare(right.category.String(), left.category.String()),
			)
		})
	}
	return best
}

// addUse joins a use to the one of the same category. A store has one or two
// categories: a map would cost more.
func addUse(uses []categoryUse, added categoryUse) []categoryUse {
	for index := range uses {
		if uses[index].category == added.category {
			uses[index].count += added.count
			if added.last.Compare(uses[index].last) > 0 {
				uses[index].last = added.last
			}
			return uses
		}
	}
	return append(uses, added)
}

// For returns the category that an entry probably has, or [category.Other] when
// nothing tells.
func (s *Suggestions) For(description string, direction flow.Direction) category.ID {
	merchant := merchantOf(description)
	if learned, exists := s.learned[suggestionKey{merchant, direction}]; exists {
		return learned
	}
	if usual, exists := s.inUse[usualCategory(merchant, direction)]; exists {
		return usual
	}
	return category.Other
}

func replacements(categories []Category) map[category.ID]category.ID {
	byLabel := make(map[string]category.ID, len(categories))
	for index := range categories {
		if !categories[index].Removed {
			byLabel[strings.ToLower(categories[index].Label)] = categories[index].ID
		}
	}
	inUse := make(map[category.ID]category.ID, len(categories))
	for index := range categories {
		if current, exists := byLabel[strings.ToLower(categories[index].Label)]; exists {
			inUse[categories[index].ID] = current
		}
	}
	return inUse
}

// merchantOf reduces a description to its words. Banks add numbers to the name
// of a store, and they change every time: "UBER *TRIP 8842" is "uber trip".
func merchantOf(description string) string {
	return strings.Join(strings.FieldsFunc(foldText(description), func(letter rune) bool {
		return !unicode.IsLetter(letter)
	}), " ")
}

// usualCategory looks for the longest keyword first: "uber eats" is food, though
// "uber" alone is transport.
func usualCategory(merchant string, direction flow.Direction) category.ID {
	keywords := expenseKeywords
	if direction == flow.Income {
		keywords = incomeKeywords
	}
	words := strings.Fields(merchant)
	for length := min(maxKeywordWords, len(words)); length > 0; length-- {
		for start := range len(words) - length + 1 {
			if found, exists := keywords[strings.Join(words[start:start+length], " ")]; exists {
				return found
			}
		}
	}
	return category.ID{}
}
