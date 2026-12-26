package ledger_test

import (
	"testing"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// The size of the data of somebody with five years of use.
const (
	benchEntriesOfMonth = 100
	benchMonths         = 60
)

func BenchmarkViewMonth(b *testing.B) {
	month := calendar.MonthOf(calendar.Date{}.Time())
	transactions := make([]ledger.Transaction, 0, benchEntriesOfMonth)
	builtins := category.Builtins()
	for index := range benchEntriesOfMonth {
		transactions = append(transactions, ledger.Transaction{
			ID: uuid.New(), Description: "Padaria do João", Note: "com desconto", Category: builtins[index%len(builtins)].ID,
			Direction: flow.Expense, Amount: 1990, Date: month.Day(1 + index*28/benchEntriesOfMonth),
		})
	}
	b.ReportAllocs()

	for b.Loop() {
		ledger.ViewMonth(month, transactions, &ledger.Filter{})
	}
}

func BenchmarkViewHistory(b *testing.B) {
	first := calendar.MonthOf(calendar.Date{}.Time())
	builtins := category.Builtins()
	archives := make([]ledger.Archive, 0, benchMonths)
	totals := make([]ledger.ArchivedTotal, 0, benchMonths*len(builtins))
	for ahead := range benchMonths {
		month := first.AddMonths(ahead)
		archive := ledger.Archive{ID: uuid.New(), Name: ledger.ClosingName(month), Origin: ledger.Closing, Month: &month}
		archives = append(archives, archive)
		for _, builtin := range builtins {
			totals = append(totals, ledger.ArchivedTotal{
				ArchiveID: archive.ID, Month: month, Category: builtin.ID, Direction: flow.Expense, Amount: 1990, Count: 3,
			})
		}
	}
	b.ReportAllocs()

	for b.Loop() {
		ledger.ViewHistory(archives, totals)
	}
}
