package ledger

import (
	"slices"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// ReviewedEntry is an entry of a file, and what a person should know about it
// before recording it.
type ReviewedEntry struct {
	Entry

	// Repeats is the description of an entry that the owner already has, with the
	// same day, direction and amount. The day of a purchase with a coupon may be up to
	// [CouponMatchDays] away. Most entries have none.
	Repeats string `json:"repeats,omitempty"`
	// Closed tells that the month of the entry is closed: it cannot be recorded.
	Closed bool `json:"closed"`
	// Unknown is the account that the file names and the owner does not have. Most
	// entries have none.
	Unknown *UnknownAccount `json:"unknown_account,omitempty"`
}

// UnknownAccount is an account that only a file knows.
type UnknownAccount struct {
	Name string `json:"name"`
	// Note is the one of the entry once the account exists: it no longer has to keep
	// the name.
	Note string `json:"note"`
}

// known is an entry that a line of a file may repeat.
type known struct {
	description string
	merchant    string
	account     uuid.UUID
	hasCoupon   bool
	// file is the last one that repeated the entry: a file repeats it only once,
	// since two coffees of the same price are two entries.
	file int
}

// movementKey is what two records of the same movement have in common: the bank
// and the person rarely describe it with the same words.
type movementKey struct {
	date      calendar.Date
	direction flow.Direction
	amount    money.Cents
}

// ReviewFiles compares the entries of files with what the owner already has, and
// each file with the ones before it: statements often overlap.
//
// Parameters:
//   - files: files whose entries are already normalized
//   - stored: every entry of the months that the files touch, and of the ones around
//   - accounts: every account of the owner, removed ones included
//
// It returns the entries of every file, sorted by day.
func ReviewFiles(
	files []ImportedFile,
	stored []Transaction,
	accounts []AccountBalance,
) []ReviewedEntry {
	size := 0
	for index := range files {
		size += len(files[index].Entries)
	}
	closed := make(map[calendar.Month]bool)
	seen := make(map[movementKey][]known, len(stored)+size)
	current := currentAccounts(accounts)
	for index := range stored {
		closed[stored[index].Date.Month()] = stored[index].Archived
		entry := stored[index].Entry
		if account, exists := current[entry.Account]; exists {
			entry.Account = account
		}
		remember(seen, &entry, stored[index].HasCoupon)
	}

	reviewed := make([]ReviewedEntry, 0, size)
	for index := range files {
		start := len(reviewed)
		for _, entry := range files[index].Entries {
			reviewed = append(reviewed, ReviewedEntry{Entry: entry, Closed: closed[entry.Date.Month()]})
		}
		markRepeated(reviewed[start:], seen, index+1)
	}
	slices.SortStableFunc(reviewed, func(left, right ReviewedEntry) int { //nolint:gocritic // signature of slices
		return left.Date.Compare(right.Date)
	})
	return reviewed
}

// currentAccounts tells which account a file means with the name of each one.
func currentAccounts(accounts []AccountBalance) map[uuid.UUID]uuid.UUID {
	byName := AccountsByName(accounts)
	current := make(map[uuid.UUID]uuid.UUID, len(accounts))
	for index := range accounts {
		current[accounts[index].ID] = byName[strings.ToLower(accounts[index].Name)]
	}
	return current
}

// markRepeated pairs the entries that also have the same description first, so
// that each of the others is paired with what is left.
//
// Parameters:
//   - entries: entries of one file, to mark
//   - seen: entries that they may repeat; the new ones are added to it
//   - file: number of the file, from 1
func markRepeated(entries []ReviewedEntry, seen map[movementKey][]known, file int) {
	for index := range entries {
		entry := &entries[index]
		merchant := merchantOf(entry.Description)
		entry.Repeats = pair(seen[keyOf(&entry.Entry)], file, func(candidate *known) bool {
			return candidate.merchant == merchant && MayBeSameAccount(candidate.account, entry.Account)
		})
	}
	for index := range entries {
		entry := &entries[index]
		if entry.Repeats == "" {
			entry.Repeats = pair(seen[keyOf(&entry.Entry)], file, func(candidate *known) bool {
				return MayBeSameAccount(candidate.account, entry.Account)
			})
		}
	}
	for index := range entries {
		entry := &entries[index]
		if entry.Repeats == "" {
			entry.Repeats = pairPurchase(seen, file, &entry.Entry)
		}
	}
	for index := range entries {
		if entries[index].Repeats == "" {
			remember(seen, &entries[index].Entry, false)
		}
	}
}

// pairPurchase looks for a purchase with a coupon on the days around, the closest first:
// the coupon has the day of the purchase, and a bank may record it later.
func pairPurchase(seen map[movementKey][]known, file int, entry *Entry) string {
	fits := func(candidate *known) bool {
		return candidate.hasCoupon && MayBeSameAccount(candidate.account, entry.Account)
	}
	key := keyOf(entry)
	for distance := 1; distance <= CouponMatchDays; distance++ {
		for _, days := range [...]int{-distance, distance} {
			key.date = calendar.DateOf(entry.Date.Time().AddDate(0, 0, days))
			if repeats := pair(seen[key], file, fits); repeats != "" {
				return repeats
			}
		}
	}
	return ""
}

// pair takes the first candidate that fits and that the file has not repeated
// yet, and returns its description.
func pair(candidates []known, file int, fits func(*known) bool) string {
	for index := range candidates {
		if candidates[index].file != file && fits(&candidates[index]) {
			candidates[index].file = file
			return candidates[index].description
		}
	}
	return ""
}

func remember(
	seen map[movementKey][]known,
	entry *Entry,
	hasCoupon bool,
) {
	key := keyOf(entry)
	seen[key] = append(seen[key], known{
		description: entry.Description,
		merchant:    merchantOf(entry.Description),
		account:     entry.Account,
		hasCoupon:   hasCoupon,
	})
}

func keyOf(entry *Entry) movementKey {
	return movementKey{date: entry.Date, direction: entry.Direction, amount: entry.Amount}
}
