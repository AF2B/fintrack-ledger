package ledger

import (
	"errors"
	"fmt"
	"math"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
)

// Backup is everything the ledger keeps about an owner. Restoring one brings
// back exactly the state it was taken from.
type Backup struct {
	Categories   []Category          `json:"categories"`
	Recurring    []Recurring         `json:"recurring"`
	Accounts     []Account           `json:"accounts"`
	Transfers    []Transfer          `json:"transfers"`
	Archives     []Archive           `json:"archives"`
	Transactions []BackupTransaction `json:"transactions"`
	Receipts     []Receipt           `json:"receipts"`
	Coupons      []EntryCoupon       `json:"coupons"`
}

// BackupTransaction is an entry with every link it has.
type BackupTransaction struct {
	Transaction

	ArchiveID      *uuid.UUID      `json:"archive_id,omitempty"`
	RecurringID    *uuid.UUID      `json:"recurring_id,omitempty"`
	RecurringMonth *calendar.Month `json:"recurring_month,omitempty"`
}

// Validate checks every item and every link between them. The error joins one
// [FieldError] per invalid item, such as "transactions[3]".
func (b *Backup) Validate() error {
	rules := backupRules{
		categories:   make(map[category.ID]bool, len(category.Builtins())+len(b.Categories)),
		accounts:     map[uuid.UUID]bool{uuid.Nil: true}, // no account is always accepted
		archives:     make(map[uuid.UUID]*Archive, len(b.Archives)),
		closedMonths: make(map[calendar.Month]bool, len(b.Archives)),
		unproved:     make(map[uuid.UUID]bool, len(b.Transactions)),
		unread:       make(map[uuid.UUID]bool, len(b.Transactions)),
		keys:         make(map[string]bool, len(b.Coupons)),
	}
	for _, builtin := range category.Builtins() {
		rules.categories[builtin.ID] = true
	}
	// In this order: later items refer to the earlier ones.
	return errors.Join(
		checkItems("categories", b.Categories, rules.acceptsCategory),
		checkItems("accounts", b.Accounts, rules.acceptsAccount),
		checkItems("transfers", b.Transfers, rules.acceptsTransfer),
		checkItems("archives", b.Archives, rules.acceptsArchive),
		checkItems("recurring", b.Recurring, rules.acceptsRecurring),
		checkItems("transactions", b.Transactions, rules.acceptsTransaction),
		checkItems("receipts", b.Receipts, rules.acceptsReceipt),
		checkItems("coupons", b.Coupons, rules.acceptsCoupon),
	)
}

// checkItems joins one [FieldError] per item that is not accepted.
func checkItems[T any](
	list string,
	items []T,
	accepts func(item *T) bool,
) error {
	var problems []error // nil on purpose: almost always empty
	for index := range items {
		if !accepts(&items[index]) {
			problems = append(problems, &FieldError{Field: fmt.Sprintf("%s[%d]", list, index)})
		}
	}
	return errors.Join(problems...)
}

// backupRules holds what was accepted so far: later items refer to it.
type backupRules struct {
	categories   map[category.ID]bool
	accounts     map[uuid.UUID]bool
	archives     map[uuid.UUID]*Archive
	closedMonths map[calendar.Month]bool
	// unproved has the entries that no receipt refers to so far.
	unproved     map[uuid.UUID]bool
	receiptBytes int
	// unread has the entries that no coupon refers to so far.
	unread map[uuid.UUID]bool
	keys   map[string]bool
}

func (r *backupRules) acceptsCategory(item *Category) bool {
	_, isCustom := item.ID.CustomID()
	_, err := CategoryInput{Label: item.Label, Icon: item.Icon}.checked()
	if !isCustom || err != nil || r.categories[item.ID] {
		return false
	}
	r.categories[item.ID] = true
	return true
}

func (r *backupRules) acceptsAccount(item *Account) bool {
	_, err := item.Normalized()
	if err != nil || r.accounts[item.ID] {
		return false
	}
	r.accounts[item.ID] = true
	return true
}

func (r *backupRules) acceptsTransfer(item *Transfer) bool {
	_, err := item.Normalized()
	return err == nil && item.ID != uuid.Nil && r.accounts[item.From] && r.accounts[item.To]
}

func (r *backupRules) acceptsArchive(item *Archive) bool {
	_, repeated := r.archives[item.ID]
	if repeated || item.ID == uuid.Nil || item.Name == "" || strings.Contains(item.Name, nul) ||
		item.RegisteredOn.IsZero() {
		return false
	}
	switch item.Origin {
	case Closing:
		if item.Month == nil || r.closedMonths[*item.Month] {
			return false
		}
		r.closedMonths[*item.Month] = true
	case Import:
		if item.Month != nil {
			return false
		}
	default:
		return false
	}
	r.archives[item.ID] = item
	return true
}

func (r *backupRules) acceptsRecurring(item *Recurring) bool {
	_, err := item.Normalized()
	return err == nil && item.ID != uuid.Nil && r.categories[item.Category] && r.accounts[item.Account]
}

func (r *backupRules) acceptsTransaction(item *BackupTransaction) bool {
	r.unproved[item.ID] = true
	r.unread[item.ID] = true
	_, err := item.Normalized()
	return err == nil &&
		item.ID != uuid.Nil &&
		r.categories[item.Category] &&
		r.accounts[item.Account] &&
		(item.RecurringID == nil) == (item.RecurringMonth == nil) &&
		isPlaced(item.Installment) &&
		r.acceptsPlace(item)
}

func (r *backupRules) acceptsReceipt(item *Receipt) bool {
	_, err := item.Format()
	r.receiptBytes += len(item.Content)
	if err != nil || !r.unproved[item.TransactionID] ||
		len(item.Content) > MaxReceiptBytes || r.receiptBytes > MaxReceiptsBytes {
		return false
	}
	delete(r.unproved, item.TransactionID)
	return true
}

func (r *backupRules) acceptsCoupon(item *EntryCoupon) bool {
	if item.Check() != nil || !r.unread[item.TransactionID] || r.keys[item.Key] {
		return false
	}
	delete(r.unread, item.TransactionID)
	r.keys[item.Key] = true
	return true
}

// acceptsPlace keeps the rule that a closed month has no open entry.
func (r *backupRules) acceptsPlace(item *BackupTransaction) bool {
	month := item.Date.Month()
	if item.ArchiveID == nil {
		return !r.closedMonths[month]
	}
	archive, exists := r.archives[*item.ArchiveID]
	return exists && (archive.Month == nil || *archive.Month == month)
}

func isPlaced(installment *Installment) bool {
	return installment == nil ||
		(installment.PlanID != uuid.Nil &&
			installment.Number >= 1 &&
			installment.Number <= installment.Count &&
			installment.Count <= math.MaxInt32) // what the database keeps
}
