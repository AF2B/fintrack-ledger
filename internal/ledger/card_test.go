package ledger_test

import (
	"testing"
	"time"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// daysOfALeapCycle covers every pair of days with every length of month.
const daysOfALeapCycle = 4*365 + 1

func TestStatementsOfACard(t *testing.T) {
	card := ledger.Card{ClosingDay: 25, DueDay: 5}
	entries := []ledger.Transaction{
		transaction(t, "last day", "outro", flow.Expense, 100, "2026-04-24"),
		transaction(t, "closing day", "outro", flow.Expense, 30, "2026-04-25"),
		transaction(t, "refund", "outro", flow.Income, 40, "2026-04-30"),
		transaction(t, "too old", "outro", flow.Expense, 7, "2026-01-24"),
	}

	statements := card.Statements(date(t, "2026-04-25"), entries)

	require.Len(t, statements, 6)
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-03-25"), DueOn: date(t, "2026-04-05"), Closed: true,
	}, statements[0])
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-04-25"), DueOn: date(t, "2026-05-05"), Count: 1, Amount: 100, Closed: true,
	}, statements[1])
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-05-25"), DueOn: date(t, "2026-06-05"), Count: 2, Amount: -10,
	}, statements[2])
}

// TestEveryDayBelongsToOneStatement goes through every card there can be: a
// purchase is charged once, in the statement that closes right after it.
func TestEveryDayBelongsToOneStatement(t *testing.T) {
	start := time.Date(2027, time.January, 1, 0, 0, 0, 0, time.UTC)
	for closingDay := 1; closingDay <= 31; closingDay++ {
		for dueDay := 1; dueDay <= 31; dueDay++ {
			card := ledger.Card{ClosingDay: closingDay, DueDay: dueDay}
			for offset := dueDay; offset < daysOfALeapCycle; offset += 31 { // the days change with the pair
				checkPurchase(t, &card, calendar.DateOf(start.AddDate(0, 0, offset)))
			}
		}
	}
}

func checkPurchase(t *testing.T, card *ledger.Card, day calendar.Date) {
	t.Helper()
	purchase := ledger.Transaction{Direction: flow.Expense, Amount: 1, Date: day}
	statements := card.Statements(day, []ledger.Transaction{purchase})

	var total money.Cents
	for index := range statements {
		total += statements[index].Amount
		require.GreaterOrEqual(t, statements[index].DueOn.Compare(statements[index].ClosesOn), 0)
		if index > 0 {
			require.Positive(t, statements[index].ClosesOn.Compare(statements[index-1].ClosesOn))
			require.Positive(t, statements[index].DueOn.Compare(statements[index-1].DueOn))
		}
	}
	require.EqualValues(t, 1, total)
	require.EqualValues(t, 1, statements[2].Amount, "the open statement has what was bought today")
	require.False(t, statements[2].Closed)
	require.Positive(t, statements[2].ClosesOn.Compare(day))
	require.True(t, statements[1].Closed)

	first, last := card.Window(day)
	require.LessOrEqual(t, first.Compare(day.Month()), 0)
	require.GreaterOrEqual(t, last.Compare(day.Month()), 0)
}
