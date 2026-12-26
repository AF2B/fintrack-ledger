package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestUpcomingExpensesCrossTheMonth(t *testing.T) {
	today, err := calendar.ParseDate("2026-01-28")
	require.NoError(t, err)
	repeats := func(description string, direction flow.Direction, day int) ledger.Recurring {
		return ledger.Recurring{
			Description: description, Category: category.Other, Direction: direction, Amount: 1, Day: day,
		}
	}
	recurring := []ledger.Recurring{
		repeats("last of the window", flow.Expense, 4),
		repeats("after it", flow.Expense, 5),
		repeats("today", flow.Expense, 28),
		repeats("yesterday", flow.Expense, 27),
		repeats("income", flow.Income, 30),
		repeats("already recorded", flow.Expense, 31),
	}
	recorded := ledger.Transaction{Entry: *recurring[5].In(today.Month())}
	recorded.Note = "changed"

	upcoming := ledger.Upcoming(today, []ledger.Transaction{recorded}, recurring, nil)

	found := make([]string, 0, len(upcoming))
	for _, expense := range upcoming {
		mark := ""
		if expense.Recorded {
			mark = " recorded"
		}
		found = append(found, expense.Date.String()+" "+expense.Description+mark)
	}
	require.Equal(t, []string{
		"2026-01-28 today", "2026-01-31 already recorded recorded", "2026-02-04 last of the window",
	}, found)
}

func TestARecordedEntryCountsOnceWhateverItsAccount(t *testing.T) {
	month := april(t)
	rent := ledger.Recurring{
		Description: "Aluguel", Category: category.Other, Direction: flow.Expense, Amount: 100, Day: 5, Account: uuid.New(),
	}
	recorded := ledger.Transaction{Entry: *rent.In(month)}
	recorded.Account = uuid.Nil

	forecast := ledger.NewForecast(0, month, []ledger.Transaction{recorded}, []ledger.Recurring{rent})

	require.EqualValues(t, 100, forecast.Months[0].Summary.Expense)
}

func TestTheSameFeeOfTwoBanksCountsTwice(t *testing.T) {
	month := april(t)
	fee := ledger.Recurring{
		Description: "Tarifa", Category: category.Other, Direction: flow.Expense, Amount: 100, Day: 5, Account: uuid.New(),
	}
	other := fee
	other.Account = uuid.New()
	recorded := ledger.Transaction{Entry: *fee.In(month)}

	forecast := ledger.NewForecast(0, month, []ledger.Transaction{recorded}, []ledger.Recurring{fee, other})

	require.EqualValues(t, 200, forecast.Months[0].Summary.Expense)
}
