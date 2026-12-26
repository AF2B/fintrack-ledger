package ledger

import (
	"errors"
	"regexp"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// CouponMatchDays is how far from the purchase a bank may record it.
	CouponMatchDays = 3
	// maxCouponItems is more than any purchase has.
	maxCouponItems = 1000
	// maxQuantity and maxUnitPrice keep the price of a basket far from the limit of
	// an int64: 100,000 units, and 1,000,000.00 each.
	maxQuantity  Quantity    = 100_000 * quantityScale
	maxUnitPrice money.Cents = 100_000_000
	// quantityScale is how many ten-thousandths a unit has.
	quantityScale = 10_000
)

// ErrInvalidAccessKey reports a text that is not the access key of a coupon.
var ErrInvalidAccessKey = errors.New("invalid access key")

var accessKeyPattern = regexp.MustCompile(`^[0-9A-Z]{44}$`)

// Quantity is how much was bought, in ten-thousandths of the unit.
type Quantity int64

// Coupon is what was bought with an entry, as the store declared it.
type Coupon struct {
	// Key identifies the purchase in the whole country.
	Key   string        `json:"access_key"`
	Store string        `json:"store"`
	Date  calendar.Date `json:"date"`
	Total money.Cents   `json:"total_cents"`
	Items []CouponItem  `json:"items"`
}

// CouponItem is a line of a coupon.
type CouponItem struct {
	Description string   `json:"description"`
	Code        string   `json:"code"`
	Quantity    Quantity `json:"quantity_e4"`
	Unit        string   `json:"unit"`
	// UnitPrice is zero for what came for free.
	UnitPrice money.Cents `json:"unit_price_cents"`
	Total     money.Cents `json:"total_cents"`
}

// EntryCoupon is a coupon and the entry that it belongs to.
type EntryCoupon struct {
	Coupon

	TransactionID uuid.UUID `json:"transaction_id"`
}

// CouponMatch tells which entries a coupon may belong to.
type CouponMatch struct {
	// Recorded is the entry that already has the coupon, or nil.
	Recorded *Transaction `json:"recorded"`
	// Similar are the open expenses of the same amount, on a day close to the
	// purchase, that have no coupon.
	Similar []Transaction `json:"similar"`
}

// ParseAccessKey accepts the 44 characters of an access key. The error is
// [ErrInvalidAccessKey] for any other text.
func ParseAccessKey(text string) (string, error) {
	if !accessKeyPattern.MatchString(text) {
		return "", ErrInvalidAccessKey
	}
	return text, nil
}

// Check returns an error that joins one [FieldError] per invalid field or item.
func (c *Coupon) Check() error {
	return errors.Join(
		check(accessKeyPattern.MatchString(c.Key), "access_key"),
		checkText("store", strings.TrimSpace(c.Store), MaxDescriptionLength),
		check(!c.Date.IsZero(), "date"),
		checkAmount("total_cents", c.Total),
		check(len(c.Items) > 0 && len(c.Items) <= maxCouponItems, "items"),
		checkItems("items", c.Items, (*CouponItem).isValid),
	)
}

func (i *CouponItem) isValid() bool {
	return checkText("", strings.TrimSpace(i.Description), MaxDescriptionLength) == nil &&
		checkOptionalText("", i.Code, MaxDescriptionLength) == nil &&
		checkOptionalText("", i.Unit, MaxDescriptionLength) == nil &&
		i.Quantity > 0 && i.Quantity <= maxQuantity &&
		i.UnitPrice >= 0 && i.UnitPrice <= maxUnitPrice &&
		i.Total >= 0 && i.Total <= money.MaxAmount
}
