package postgres_test

import (
	"fmt"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/postgres"
)

const benchEntriesOfMonth = 100

func BenchmarkMonth(b *testing.B) {
	database := openTestDatabase(b)
	require.NoError(b, postgres.Migrate(database))
	store, owner := postgres.NewStore(database), ledger.OwnerID(uuid.New())
	day, err := calendar.ParseDate("2026-04-15")
	require.NoError(b, err)
	entries := make([]ledger.Entry, 0, benchEntriesOfMonth)
	for index := range benchEntriesOfMonth {
		entries = append(entries, ledger.Entry{
			Description: fmt.Sprintf("Entry %d", index), Category: category.Other,
			Direction: flow.Expense, Amount: 1990, Date: day,
		})
	}
	require.NoError(b, store.CreateBatch(b.Context(), owner, nil, entries))
	b.ReportAllocs()

	for b.Loop() {
		month, err := store.Month(b.Context(), owner, day.Month())
		require.NoError(b, err)
		require.Len(b, month, benchEntriesOfMonth)
	}
}
