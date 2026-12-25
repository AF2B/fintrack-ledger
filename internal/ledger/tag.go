package ledger

import (
	"cmp"
	"slices"
	"strings"
	"unicode"

	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// TagMark starts a tag in the note of an entry, as in "#férias".
	TagMark = '#'
	// tagsPerNote is above what people write, which is one or two.
	tagsPerNote = 4
	// tagsPerMonth is above the subjects that a person follows in a month.
	tagsPerMonth = 16
)

// TagTotal is what the entries with one tag add up to. An entry with two tags
// counts in both, so the totals of the tags do not add up to the month.
type TagTotal struct {
	Tag     string      `json:"tag"`
	Count   int         `json:"count"`
	Income  money.Cents `json:"income_cents"`
	Expense money.Cents `json:"expense_cents"`
}

// Tags returns the tags of the note, in lower case, without the mark and in the
// order they were written. A tag that repeats, with or without accents, comes
// once.
//
// A tag has at least one letter, so that "pedido #123" has none.
func (e *Entry) Tags() []string {
	if !strings.ContainsRune(e.Note, TagMark) {
		return nil // the usual note, for which nothing is worth allocating
	}
	tags := make([]string, 0, tagsPerNote)
	previous := ' '
	for start, letter := range e.Note {
		if letter == TagMark && !isTagLetter(previous) {
			tag := tagAt(e.Note[start+len(string(TagMark)):])
			if tag != "" && !containsTag(tags, tag) {
				tags = append(tags, tag)
			}
		}
		previous = letter
	}
	return tags
}

// totalTags adds up the entries of each tag, the largest total first.
func totalTags(transactions []Transaction) []TagTotal {
	places := make(map[string]int, tagsPerMonth)
	totals := make([]TagTotal, 0, tagsPerMonth)
	for index := range transactions {
		for _, tag := range transactions[index].Tags() {
			key := foldText(tag)
			place, isKnown := places[key]
			if !isKnown {
				place = len(totals)
				places[key] = place
				totals = append(totals, TagTotal{Tag: tag})
			}
			totals[place].add(&transactions[index].Entry)
		}
	}
	slices.SortFunc(totals, func(left, right TagTotal) int {
		return cmp.Or(
			cmp.Compare(right.Income+right.Expense, left.Income+left.Expense),
			cmp.Compare(left.Tag, right.Tag),
		)
	})
	return totals
}

func (t *TagTotal) add(entry *Entry) {
	t.Count++
	switch entry.Direction {
	case flow.Income:
		t.Income += entry.Amount
	case flow.Expense:
		t.Expense += entry.Amount
	}
}

// tagAt returns the tag that a text starts with, or nothing.
func tagAt(text string) string {
	end := strings.IndexFunc(text, func(letter rune) bool { return !isTagLetter(letter) })
	if end >= 0 {
		text = text[:end]
	}
	if !strings.ContainsFunc(text, unicode.IsLetter) {
		return ""
	}
	return strings.ToLower(text)
}

// isTagLetter accepts accents written as a mark after the letter.
func isTagLetter(letter rune) bool {
	return letter == '-' || letter == '_' ||
		unicode.IsLetter(letter) || unicode.IsDigit(letter) || unicode.Is(unicode.Mn, letter)
}

func containsTag(tags []string, wanted string) bool {
	folded := foldText(wanted)
	return slices.ContainsFunc(tags, func(tag string) bool { return foldText(tag) == folded })
}
