package postgres

import (
	"context"
	"sync"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// turns makes the writes of one owner wait for each other before they take a
// connection. The database already keeps them apart, but there each one waits
// with a connection in hand: a few writes of one person, behind a slow one, would
// leave none for everybody else.
//
// The lock of the database stays: it is the one that other instances see.
type turns struct {
	mu      sync.Mutex
	byOwner map[ledger.OwnerID]*turn // only owners that are writing now
}

// turn is the place of one owner. The channel holds a value while somebody has it.
type turn struct {
	taken  chan struct{}
	people int // who has the turn and who waits for it; guarded by turns.mu
}

func newTurns() *turns {
	return &turns{byOwner: make(map[ledger.OwnerID]*turn)} // no size: it is empty most of the time
}

// wait returns when it is the turn of the caller, who must call done after the
// write. The error is the one of ctx, when it ends first.
func (t *turns) wait(ctx context.Context, owner ledger.OwnerID) (done func(), err error) {
	place := t.join(owner)
	select {
	case place.taken <- struct{}{}:
		return func() {
			<-place.taken
			t.leave(owner, place)
		}, nil
	case <-ctx.Done():
		t.leave(owner, place)
		return nil, ctx.Err()
	}
}

func (t *turns) join(owner ledger.OwnerID) *turn {
	t.mu.Lock()
	defer t.mu.Unlock()

	place, exists := t.byOwner[owner]
	if !exists {
		place = &turn{taken: make(chan struct{}, 1)}
		t.byOwner[owner] = place
	}
	place.people++
	return place
}

// leave forgets the owner when nobody else is there, so that the map never grows
// with the number of people.
func (t *turns) leave(owner ledger.OwnerID, place *turn) {
	t.mu.Lock()
	defer t.mu.Unlock()

	place.people--
	if place.people == 0 {
		delete(t.byOwner, owner)
	}
}
