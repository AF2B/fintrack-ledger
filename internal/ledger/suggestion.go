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
	// The best use of each description comes first, and only the first one counts.
	ranked := slices.SortedFunc(slices.Values(uses), func(left, right CategoryUse) int {
		return cmp.Or(
			cmp.Compare(right.Count, left.Count),
			right.Last.Compare(left.Last),
			cmp.Compare(left.Category.String(), right.Category.String()),
		)
	})
	for index := range ranked {
		key := suggestionKey{merchantOf(ranked[index].Description), ranked[index].Direction}
		current, isInUse := suggestions.inUse[ranked[index].Category]
		if _, isKnown := suggestions.learned[key]; isKnown || !isInUse || key.merchant == "" {
			continue
		}
		suggestions.learned[key] = current
	}
	return suggestions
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
