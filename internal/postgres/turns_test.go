package postgres_test

import (
	"context"
	"fmt"
	"sync"
	"testing"
	"time"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5/pgxpool"
	"github.com/stretchr/testify/require"
	"golang.org/x/sync/errgroup"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/postgres"
)

const (
	fewConnections = 3
	manyWrites     = 4 * fewConnections
	// manyReads gives every write the time to ask for a connection.
	manyReads     = 50
	longestAnswer = 5 * time.Second
)

func TestWritesOfOnePersonLeaveConnectionsForTheOthers(t *testing.T) {
	store, database := openSmallStore(t)
	busy, other := ledger.OwnerID(uuid.New()), ledger.OwnerID(uuid.New())
	release := holdWrites(t, database, busy)

	var writes errgroup.Group
	for number := range manyWrites {
		writes.Go(func() error { return createCategory(t.Context(), store, busy, number) })
	}
	for range manyReads {
		ctx, cancel := context.WithTimeout(t.Context(), longestAnswer)
		_, err := store.Categories(ctx, other)
		cancel()
		require.NoError(t, err)
	}
	release()

	require.NoError(t, writes.Wait())
	created, err := store.Categories(t.Context(), busy)
	require.NoError(t, err)
	require.Len(t, created, manyWrites)
}

func TestWriteThatGivesUpLeavesItsTurn(t *testing.T) {
	store, database := openSmallStore(t)
	owner := ledger.OwnerID(uuid.New())
	release := holdWrites(t, database, owner)

	ctx, giveUp := context.WithCancel(t.Context())
	var writes errgroup.Group
	for number := range manyWrites {
		writes.Go(func() error { return createCategory(ctx, store, owner, number) })
	}
	giveUp()
	require.ErrorIs(t, writes.Wait(), context.Canceled)
	release()

	require.NoError(t, createCategory(t.Context(), store, owner, manyWrites))
}

func createCategory(
	ctx context.Context,
	store *postgres.Store,
	owner ledger.OwnerID,
	number int,
) error {
	_, err := store.CreateCategory(ctx, owner, ledger.CategoryInput{Label: fmt.Sprintf("Category %d", number), Icon: "📦"})
	return err
}

// openSmallStore returns a store with a few connections, and a pool of its own
// for the test.
func openSmallStore(t *testing.T) (*postgres.Store, *pgxpool.Pool) {
	t.Helper()
	database := openTestDatabase(t)
	require.NoError(t, postgres.Migrate(database))

	settings := database.Config()
	settings.MaxConns = fewConnections
	small, err := pgxpool.NewWithConfig(t.Context(), settings)
	require.NoError(t, err)
	t.Cleanup(small.Close)
	return postgres.NewStore(small), database
}

// holdWrites does what a slow write does, as the import of a large file: no other
// write of the owner goes on until the release.
func holdWrites(t *testing.T, database *pgxpool.Pool, owner ledger.OwnerID) (release func()) {
	t.Helper()
	tx, err := database.Begin(t.Context())
	require.NoError(t, err)
	_, err = tx.Exec(t.Context(), `SELECT pg_advisory_xact_lock(hashtextextended($1::text, 0))`, uuid.UUID(owner))
	require.NoError(t, err)
	release = sync.OnceFunc(func() { require.NoError(t, tx.Rollback(context.WithoutCancel(t.Context()))) })
	t.Cleanup(release)
	return release
}
