package ledger

import (
	"errors"
	"fmt"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
)

// Backup is everything the ledger keeps about an owner. Restoring one brings
// back exactly the state it was taken from.
type Backup struct {
	Categories   []Category          `json:"categories"`
	Recurring    []Recurring         `json:"recurring"`
	Archives     []Archive           `json:"archives"`
	Transactions []BackupTransaction `json:"transactions"`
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
		archives:     make(map[uuid.UUID]*Archive, len(b.Archives)),
		closedMonths: make(map[calendar.Month]bool, len(b.Archives)),
	}
	for _, builtin := range category.Builtins() {
		rules.categories[builtin.ID] = true
	}
	var problems []error // nil on purpose: almost always empty

	for index := range b.Categories {
		if !rules.acceptsCategory(&b.Categories[index]) {
			problems = append(problems, itemError("categories", index))
		}
	}
	for index := range b.Archives {
		if !rules.acceptsArchive(&b.Archives[index]) {
			problems = append(problems, itemError("archives", index))
		}
	}
	for index := range b.Recurring {
		if !rules.acceptsRecurring(&b.Recurring[index]) {
			problems = append(problems, itemError("recurring", index))
		}
	}
	for index := range b.Transactions {
		if !rules.acceptsTransaction(&b.Transactions[index]) {
			problems = append(problems, itemError("transactions", index))
		}
	}
	return errors.Join(problems...)
}

// backupRules holds what was accepted so far: later items refer to it.
type backupRules struct {
	categories   map[category.ID]bool
	archives     map[uuid.UUID]*Archive
	closedMonths map[calendar.Month]bool
}

func (r *backupRules) acceptsCategory(item *Category) bool {
	_, isCustom := item.ID.CustomID()
	_, err := CategoryInput{Label: item.Label, Icon: item.Icon}.Normalized()
	if !isCustom || err != nil || r.categories[item.ID] {
		return false
	}
	r.categories[item.ID] = true
	return true
}

func (r *backupRules) acceptsArchive(item *Archive) bool {
	_, repeated := r.archives[item.ID]
	if repeated || item.ID == uuid.Nil || item.Name == "" || item.RegisteredOn.IsZero() {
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
	return err == nil && item.ID != uuid.Nil && r.categories[item.Category]
}

func (r *backupRules) acceptsTransaction(item *BackupTransaction) bool {
	_, err := item.Normalized()
	return err == nil &&
		item.ID != uuid.Nil &&
		r.categories[item.Category] &&
		(item.RecurringID == nil) == (item.RecurringMonth == nil) &&
		isPlaced(item.Installment) &&
		r.acceptsPlace(item)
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
			installment.Number <= installment.Count)
}

func itemError(list string, index int) error {
	return &FieldError{Field: fmt.Sprintf("%s[%d]", list, index)}
}
