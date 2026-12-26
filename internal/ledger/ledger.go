// Package ledger holds the rules of the entries a person records: income,
// expenses and what is derived from them. It does no I/O and reads no clock.
package ledger

import (
	"errors"
	"fmt"
	"strings"
	"unicode/utf8"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// MaxNoteLength is the longest note of an entry, in letters.
const MaxNoteLength = 1000

// MaxDescriptionLength is the longest description of an entry, in letters.
const MaxDescriptionLength = 200

// nul is the only character that the database cannot keep in a text.
const nul = "\x00"

// Errors a caller can compare.
var (
	ErrNotFound = errors.New("not found")
	ErrInvalid  = errors.New("invalid value")
	// ErrAlreadySent reports a request that was recorded before with other values.
	ErrAlreadySent = errors.New("request already recorded with other values")
)

// OwnerID identifies the person the data belongs to.
type OwnerID uuid.UUID

// Entry is what a person writes about one movement of money.
type Entry struct {
	Description string         `json:"description"`
	Category    category.ID    `json:"category"`
	Direction   flow.Direction `json:"direction"`
	Amount      money.Cents    `json:"amount_cents"`
	Date        calendar.Date  `json:"date"`
	Note        string         `json:"note"`
	// Account is where the money came from or went to. The zero value is none.
	Account uuid.UUID `json:"account,omitzero"`
}

// Transaction is a stored entry.
type Transaction struct {
	Entry

	ID          uuid.UUID    `json:"id"`
	Installment *Installment `json:"installment,omitempty"`
	Archived    bool         `json:"-"`
	// HasReceipt tells that a file proves the entry, see [Receipt].
	HasReceipt bool `json:"has_receipt,omitempty"`
	// HasCoupon tells that the items of the purchase are known, see [Coupon].
	HasCoupon bool `json:"has_coupon,omitempty"`
}

// Normalized returns a copy of the entry without surrounding spaces, or an error that
// joins one [FieldError] per invalid field.
func (e *Entry) Normalized() (*Entry, error) {
	normalized := *e
	normalized.Description = strings.TrimSpace(e.Description)
	normalized.Note = strings.TrimSpace(e.Note)

	err := errors.Join(
		checkText("description", normalized.Description, MaxDescriptionLength),
		checkOptionalText("note", normalized.Note, MaxNoteLength),
		check(e.Category != category.ID{}, "category"),
		check(e.Direction != 0, "direction"),
		checkAmount("amount_cents", e.Amount),
		check(!e.Date.IsZero(), "date"),
	)
	if err != nil {
		return nil, err
	}
	return &normalized, nil
}

// FieldError reports the invalid field of an input. It matches [ErrInvalid].
type FieldError struct {
	Field string
}

// Error names the field, never its value: it may be personal.
func (e *FieldError) Error() string {
	return fmt.Sprintf("%v: %s", ErrInvalid, e.Field)
}

// Unwrap makes the error match [ErrInvalid].
func (*FieldError) Unwrap() error { return ErrInvalid }

// InvalidFields returns the field of every joined [FieldError].
func InvalidFields(cause error) []string {
	if joined, isJoined := cause.(interface{ Unwrap() []error }); isJoined { //nolint:errorlint // walks the tree
		members := joined.Unwrap()
		fields := make([]string, 0, len(members))
		for _, member := range members {
			fields = append(fields, InvalidFields(member)...)
		}
		return fields
	}
	if invalid, isField := errors.AsType[*FieldError](cause); isField {
		return []string{invalid.Field}
	}
	return nil
}

func checkText(field, text string, limit int) error {
	if text == "" {
		return &FieldError{Field: field}
	}
	return checkOptionalText(field, text, limit)
}

func checkOptionalText(field, text string, limit int) error {
	return check(!strings.Contains(text, nul) && utf8.RuneCountInString(text) <= limit, field)
}

func checkAmount(field string, amount money.Cents) error {
	return check(amount > 0 && amount <= money.MaxAmount, field)
}

func check(valid bool, field string) error {
	if valid {
		return nil
	}
	return &FieldError{Field: field}
}
