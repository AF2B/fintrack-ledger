package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestBackupValidates(t *testing.T) {
	require.NoError(t, validBackup(t).Validate())
	require.NoError(t, (&ledger.Backup{}).Validate())
}

func TestBackupRefusesBrokenItems(t *testing.T) {
	other := uuid.New()
	tests := map[string]struct {
		change func(backup *ledger.Backup)
		want   string
	}{
		"built-in category":                      {func(b *ledger.Backup) { b.Categories[0].ID = category.Other }, "categories[0]"},
		"unknown category":                       {func(b *ledger.Backup) { b.Transactions[0].Category = category.Custom(other) }, "transactions[0]"},
		"archive name that the database refuses": {func(b *ledger.Backup) { b.Archives[0].Name = "a\x00" }, "archives[0]"},
		"closing without month": {
			func(b *ledger.Backup) { b.Archives[0].Month = nil }, "archives[0]",
		},
		"open entry in a closed month": {
			func(b *ledger.Backup) { b.Transactions[0].ArchiveID = nil }, "transactions[0]",
		},
		"unknown archive": {func(b *ledger.Backup) { b.Transactions[0].ArchiveID = &other }, "transactions[0]"},
		"recurring day":   {func(b *ledger.Backup) { b.Recurring[0].Day = 40 }, "recurring[0]"},
		"installment out of the plan": {
			func(b *ledger.Backup) {
				b.Transactions[0].Installment = &ledger.Installment{PlanID: other, Number: 3, Count: 2}
			}, "transactions[0]",
		},
		"installments that the database cannot count": {
			func(b *ledger.Backup) {
				b.Transactions[0].Installment = &ledger.Installment{PlanID: other, Number: 1, Count: 3_000_000_000}
			}, "transactions[0]",
		},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			backup := validBackup(t)
			test.change(backup)
			err := backup.Validate()
			require.ErrorIs(t, err, ledger.ErrInvalid)
			require.ErrorContains(t, err, test.want)
		})
	}
}

func validBackup(t *testing.T) *ledger.Backup {
	t.Helper()
	pets := ledger.Category{ID: category.Custom(uuid.New()), Label: "Pets", Icon: "x"}
	closed := april(t)
	archive := ledger.Archive{
		ID: uuid.New(), Name: "2026-04.xlsx", Origin: ledger.Closing, Month: &closed, RegisteredOn: date(t, "2026-05-01"),
	}
	entry := transaction(t, "Ração", "outro", flow.Expense, 100, "2026-04-10")
	entry.Category = pets.ID
	return &ledger.Backup{
		Categories:   []ledger.Category{pets},
		Archives:     []ledger.Archive{archive},
		Recurring:    []ledger.Recurring{{ID: uuid.New(), RecurringInput: *recurring(t)}},
		Transactions: []ledger.BackupTransaction{{Transaction: entry, ArchiveID: &archive.ID}},
	}
}
