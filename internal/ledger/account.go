package ledger

import (
	"errors"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"
)

const maxAccountName = 40

// AccountInput is what a person writes about a place where they keep money.
type AccountInput struct {
	Name string `json:"name"`
	// Initial is what the account had before its first entry. It is negative when
	// the person owed the bank.
	Initial money.Cents `json:"initial_cents"`
	// Card is present when the account is a credit card.
	Card *Card `json:"card,omitempty"`
}

// Account is a stored account. A removed one still names old entries.
type Account struct {
	AccountInput

	ID      uuid.UUID `json:"id"`
	Removed bool      `json:"removed"`
}

// AccountBalance is an account with what it has today.
type AccountBalance struct {
	Account
	Position
}

// Position is the money of an account.
type Position struct {
	Balance money.Cents `json:"balance_cents"`
	// Scheduled is what transfers after today bring. The balance does not have it.
	Scheduled money.Cents `json:"-"`
}

// HasStatements reports whether the entries are paid by statement. A removed card
// has none: its entries go back to being paid one by one.
func (a *Account) HasStatements() bool {
	return a.Card != nil && !a.Removed
}

// Normalized returns a copy without surrounding spaces, or an error that joins
// one [FieldError] per invalid field.
func (a AccountInput) Normalized() (AccountInput, error) {
	a.Name = strings.TrimSpace(a.Name)
	var cardErr error
	if a.Card != nil {
		cardErr = a.Card.check()
	}
	err := errors.Join(
		cardErr,
		checkText("name", a.Name, maxAccountName),
		check(a.Initial >= -money.MaxAmount && a.Initial <= money.MaxAmount, "initial_cents"),
	)
	if err != nil {
		return AccountInput{}, err
	}
	return a, nil
}

// AccountsByName tells which account a name means, in lower case. A person who removes
// an account can create it again with the same name: the current one then wins.
func AccountsByName(accounts []AccountBalance) map[string]uuid.UUID {
	byName := make(map[string]uuid.UUID, len(accounts))
	for _, isRemoved := range [...]bool{false, true} {
		for index := range accounts {
			known := &accounts[index].Account
			name := strings.ToLower(known.Name)
			if _, taken := byName[name]; !taken && known.Removed == isRemoved {
				byName[name] = known.ID
			}
		}
	}
	return byName
}

// MayBeSameAccount tells whether two entries that are otherwise equal can be the same
// one. Without an account on one of the sides, nothing tells them apart.
//
// Parameters:
//   - left: account of the first entry, or [uuid.Nil]
//   - right: account of the second entry, or [uuid.Nil]
func MayBeSameAccount(left, right uuid.UUID) bool {
	return left == uuid.Nil || right == uuid.Nil || left == right
}

// TransferInput is money that a person moves between two accounts of their own.
// It changes neither the income nor the expenses of the month.
type TransferInput struct {
	From   uuid.UUID     `json:"from"`
	To     uuid.UUID     `json:"to"`
	Amount money.Cents   `json:"amount_cents"`
	Date   calendar.Date `json:"date"`
	Note   string        `json:"note"`
}

// Transfer is a stored transfer.
type Transfer struct {
	TransferInput

	ID uuid.UUID `json:"id"`
}

// Normalized returns a copy without surrounding spaces, or an error that joins
// one [FieldError] per invalid field.
func (t *TransferInput) Normalized() (*TransferInput, error) {
	normalized := *t
	normalized.Note = strings.TrimSpace(t.Note)
	err := errors.Join(
		check(t.From != uuid.Nil, "from"),
		check(t.To != uuid.Nil && t.To != t.From, "to"),
		checkAmount("amount_cents", t.Amount),
		check(!t.Date.IsZero(), "date"),
		checkOptionalText("note", normalized.Note, MaxNoteLength),
	)
	if err != nil {
		return nil, err
	}
	return &normalized, nil
}
