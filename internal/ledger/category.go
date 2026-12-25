package ledger

import (
	"errors"
	"strings"
	"unicode/utf8"

	"github.com/AF2B/fintrack-domain/category"
)

const (
	maxCategoryLabel = 40
	// maxCategoryIcon fits an emoji built from several code points.
	maxCategoryIcon     = 16
	defaultCategoryIcon = "🏷️"
)

// ErrDuplicate reports something the owner already has.
var ErrDuplicate = errors.New("already exists")

// Category is a built-in or custom category. A removed one still names old
// entries, and no new entry may use it.
type Category struct {
	category.Info

	Removed bool `json:"removed"`
}

// CategoryInput is what a person chooses for a custom category.
type CategoryInput struct {
	Label string `json:"label"`
	Icon  string `json:"icon"`
}

// Normalized trims the input and fills in the default icon.
//
// The error joins one [FieldError] per invalid field, or is [ErrDuplicate] when
// the label belongs to a built-in category.
func (c CategoryInput) Normalized() (CategoryInput, error) {
	c.Label = strings.TrimSpace(c.Label)
	c.Icon = strings.TrimSpace(c.Icon)
	if c.Icon == "" {
		c.Icon = defaultCategoryIcon
	}
	err := errors.Join(
		checkText("label", c.Label, maxCategoryLabel),
		check(utf8.RuneCountInString(c.Icon) <= maxCategoryIcon, "icon"),
	)
	if err != nil {
		return CategoryInput{}, err
	}
	for _, builtin := range category.Builtins() {
		if strings.EqualFold(builtin.Label, c.Label) {
			return CategoryInput{}, ErrDuplicate
		}
	}
	return c, nil
}

// AllCategories lists the built-in categories followed by the custom ones.
func AllCategories(custom []Category) []Category {
	builtins := category.Builtins()
	all := make([]Category, 0, len(builtins)+len(custom))
	for _, builtin := range builtins {
		all = append(all, Category{Info: builtin})
	}
	return append(all, custom...)
}
