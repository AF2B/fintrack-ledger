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

	statements := card.Statements(date(t, "2026-04-25"), ledger.Position{Balance: -130}, entries)

	require.Len(t, statements, 6)
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-03-25"), DueOn: date(t, "2026-04-05"), Closed: true,
	}, statements[0])
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-04-25"), DueOn: date(t, "2026-05-05"), Count: 1, Amount: 100, Closed: true, Remaining: 100, Payable: 100,
	}, statements[1])
	require.Equal(t, ledger.Statement{
		ClosesOn: date(t, "2026-05-25"), DueOn: date(t, "2026-06-05"), Count: 2, Amount: -10,
	}, statements[2])
}

// TestPaymentsCoverTheOldestStatementFirst goes through every payment there can
// be, and what is left always adds up to what is owed.
func TestPaymentsCoverTheOldestStatementFirst(t *testing.T) {
	const oldest, older, newer, open, later = 11, 30, 50, 20, 7
	card := ledger.Card{ClosingDay: 10, DueDay: 17}
	entries := []ledger.Transaction{
		transaction(t, "older", "outro", flow.Expense, older, "2026-03-05"),
		transaction(t, "newer", "outro", flow.Expense, newer, "2026-04-05"),
		transaction(t, "open", "outro", flow.Expense, open, "2026-04-12"),
		transaction(t, "after today", "outro", flow.Expense, later, "2026-04-20"),
	}
	for paid := money.Cents(0); paid <= oldest+older+newer+open; paid++ {
		for scheduled := money.Cents(0); scheduled <= oldest+older+newer+open; scheduled++ {
			position := ledger.Position{Balance: paid - oldest - older - newer - open, Scheduled: scheduled}
			statements := card.Statements(date(t, "2026-04-15"), position, entries)
			first, second := &statements[0], &statements[1]

			covered := paid + scheduled
			require.Equal(t, max(oldest-covered, 0), first.Carried)
			require.Zero(t, second.Carried)
			require.Equal(t, max(oldest+older-covered, 0), first.Payable, "paid %d, scheduled %d", paid, scheduled)
			require.Equal(t, second.Remaining, second.Payable)
			require.Zero(t, statements[2].Payable, "the open one is not due yet")
			require.Equal(t, max(oldest+older-covered, 0), first.Remaining+first.Carried, "paid %d, scheduled %d", paid, scheduled)
			require.Equal(t, max(oldest+older+newer-covered, 0), first.Remaining+first.Carried+second.Remaining, "paid %d, scheduled %d", paid, scheduled)
			require.Equal(t, max(min(older, oldest+older-paid), 0), first.Remaining+first.Scheduled, "what is scheduled is still owed")
			require.Equal(t, max(min(older+newer, oldest+older+newer-paid), 0),
				first.Remaining+first.Scheduled+second.Remaining+second.Scheduled)
			require.EqualValues(t, open+later, statements[2].Amount)
			require.Zero(t, statements[2].Remaining+statements[2].Scheduled)
		}
	}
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
	statements := card.Statements(day, ledger.Position{Balance: -1}, []ledger.Transaction{purchase})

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
	widestFirst, widestLast := ledger.CardsWindow(day)
	require.LessOrEqual(t, widestFirst.Compare(first), 0)
	require.GreaterOrEqual(t, widestLast.Compare(last), 0)
	require.LessOrEqual(t, first.Compare(day.Month()), 0)
	require.GreaterOrEqual(t, last.Compare(day.Month()), 0)
}

// TestEveryEntryIsInTheStatementThatCountsIt goes through every closing day, with an
// entry on each day of the window.
func TestEveryEntryIsInTheStatementThatCountsIt(t *testing.T) {
	today := date(t, "2026-03-15")
	for closingDay := 1; closingDay <= 31; closingDay++ {
		card := ledger.Card{ClosingDay: closingDay, DueDay: 5}
		first, last := card.Window(today)
		end := last.AddMonths(1).Day(1)
		entries := make([]ledger.Transaction, 0, daysOfALeapCycle)
		for day := first.Day(1); day.Compare(end) < 0; day = calendar.DateOf(day.Time().AddDate(0, 0, 1)) {
			entries = append(entries, transaction(t, "x", "outro", flow.Expense, 1, day.String()))
		}
		for _, statement := range card.Statements(today, ledger.Position{}, entries) {
			found, err := card.StatementEntries(statement.ClosesOn, entries)
			require.NoError(t, err)
			require.Equal(t, statement.Count, found.Count)
			require.Equal(t, -statement.Amount, found.Summary.Balance)
		}
	}
}
