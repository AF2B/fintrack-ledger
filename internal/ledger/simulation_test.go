package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestEachChangeOfAScenarioMovesTheBalance(t *testing.T) {
	today := day(t, "2026-04-10")
	may, june := today.Month().AddMonths(1), today.Month().AddMonths(2)
	known := household(t, today)
	salary, plan := known.Recurring[0].ID, known.Transactions[1].Installment.PlanID
	tests := []struct {
		name     string
		scenario ledger.Scenario
		want     []money.Cents // what each month has more or less than before
	}{
		{"nothing", ledger.Scenario{}, []money.Cents{0, 0, 0, 0}},
		{"a purchase at once", ledger.Scenario{
			Purchases: []ledger.Purchase{{Amount: 100, Installments: 1, Date: may.Day(3)}},
		}, []money.Cents{0, -100, 0, 0}},
		{"a purchase in installments", ledger.Scenario{
			Purchases: []ledger.Purchase{{Amount: 100, Installments: 3, Date: today}},
		}, []money.Cents{-33, -33, -34, 0}},
		{"a new expense for some months", ledger.Scenario{
			Monthly: []ledger.MonthlyFlow{{Direction: flow.Expense, Amount: 50, From: may, Until: &june}},
		}, []money.Cents{0, -50, -50, 0}},
		{"a new income without an end", ledger.Scenario{
			Monthly: []ledger.MonthlyFlow{{Direction: flow.Income, Amount: 50, From: june}},
		}, []money.Cents{0, 0, 50, 50}},
		{"a raise", ledger.Scenario{
			Recurring: []ledger.RecurringChange{{ID: salary, Amount: 600, From: may}},
		}, []money.Cents{0, 100, 100, 100}},
		{"a raise, and then no salary", ledger.Scenario{
			Recurring: []ledger.RecurringChange{{ID: salary, From: june}, {ID: salary, Amount: 600, From: may}},
		}, []money.Cents{0, 100, -500, -500}},
		{"a plan settled with a discount", ledger.Scenario{
			Settlements: []ledger.PlanSettlement{{PlanID: plan, Amount: 15}},
		}, []money.Cents{-15, 10, 10, 0}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			test.scenario.Months = len(test.want)
			require.NoError(t, test.scenario.Check(today))

			simulation, err := ledger.Simulate(today, known, &test.scenario)

			require.NoError(t, err)
			differences := make([]money.Cents, len(test.want))
			for index := range differences {
				differences[index] = simulation.Changed.Months[index].Summary.Balance -
					simulation.Current.Months[index].Summary.Balance
			}
			require.Equal(t, test.want, differences)
		})
	}
}

func TestASettledSaleIsMoneyThatComesIn(t *testing.T) {
	today := day(t, "2026-04-10")
	known := household(t, today)
	for index := range known.Transactions {
		known.Transactions[index].Direction = flow.Income
	}
	settlement := ledger.PlanSettlement{PlanID: known.Transactions[1].Installment.PlanID, Amount: 15}

	simulation, err := ledger.Simulate(today, known, &ledger.Scenario{
		Months: 4, Settlements: []ledger.PlanSettlement{settlement},
	})
	require.NoError(t, err)
	require.Equal(t, money.Cents(15), simulation.Changed.Months[0].Summary.Income-simulation.Current.Months[0].Summary.Income)
}

func TestASimulationTellsWhenTheMoneyEnds(t *testing.T) {
	today := day(t, "2026-04-10")
	known := &ledger.Known{Starting: 250}
	scenario := &ledger.Scenario{Months: 4, Monthly: []ledger.MonthlyFlow{
		{Direction: flow.Expense, Amount: 100, From: today.Month()},
	}}

	simulation, err := ledger.Simulate(today, known, scenario)

	require.NoError(t, err)
	require.Nil(t, simulation.Current.Negative)
	require.EqualValues(t, 250, simulation.Current.Lowest)
	require.Equal(t, "2026-06", simulation.Changed.Negative.String())
	require.EqualValues(t, -150, simulation.Changed.Lowest)
	require.EqualValues(t, -100, simulation.Changed.Average)
}

func TestWhatWasAlreadySpentInTheMonthIsNotSpentAgain(t *testing.T) {
	today := day(t, "2026-04-10")
	current := today.Month()
	known := &ledger.Known{Living: map[calendar.Month]money.Cents{
		current.AddMonths(-2): 100, current.AddMonths(-1): 301, current: 50,
	}}

	simulation, err := ledger.Simulate(today, known, &ledger.Scenario{Months: 2})
	require.NoError(t, err)
	require.EqualValues(t, 200, simulation.Living, "the month before the first one does not count")
	require.EqualValues(t, 150, simulation.Current.Months[0].Summary.Expense)
	require.EqualValues(t, 200, simulation.Current.Months[1].Summary.Expense)

	chosen := money.Cents(30)
	simulation, err = ledger.Simulate(today, known, &ledger.Scenario{Months: 2, Living: &chosen})
	require.NoError(t, err)
	require.Zero(t, simulation.Current.Months[0].Summary.Expense)
	require.EqualValues(t, 30, simulation.Current.Months[1].Summary.Expense)
}

func TestAPurchaseOnACardMakesItsStatementsLarger(t *testing.T) {
	today := day(t, "2026-04-10")
	card := ledger.AccountBalance{
		ID: uuid.New(), Name: "Cartão", Card: &ledger.Card{ClosingDay: 25, DueDay: 5},
	}
	recorded := ledger.Transaction{
		Direction: flow.Expense, Amount: 70, Date: today, Account: card.ID,
	}
	known := &ledger.Known{
		Accounts: []ledger.AccountBalance{card}, CardEntries: []ledger.Transaction{recorded},
	}
	scenario := &ledger.Scenario{Months: 1, Purchases: []ledger.Purchase{
		{Amount: 100, Installments: 2, Date: today, Account: card.ID},
		{Amount: 900, Installments: 1, Date: today},
	}}

	simulation, err := ledger.Simulate(today, known, scenario)

	require.NoError(t, err)
	require.Equal(t, []ledger.CardOutlook{
		{Account: card.ID, Name: "Cartão", DueOn: day(t, "2026-05-05"), Current: 70, Changed: 120},
		{Account: card.ID, Name: "Cartão", DueOn: day(t, "2026-06-05"), Current: 0, Changed: 50},
	}, simulation.Cards)
}

func TestAScenarioRefersToWhatExists(t *testing.T) {
	today := day(t, "2026-04-10")
	known := household(t, today)
	tests := []struct {
		name     string
		scenario ledger.Scenario
		want     string
	}{
		{"account", ledger.Scenario{
			Purchases: []ledger.Purchase{{Amount: 1, Installments: 1, Date: today, Account: uuid.New()}},
		}, "purchases[0]"},
		{"recurring entry", ledger.Scenario{
			Recurring: []ledger.RecurringChange{{ID: uuid.New(), From: today.Month()}},
		}, "recurring[0]"},
		{"plan", ledger.Scenario{
			Settlements: []ledger.PlanSettlement{{PlanID: uuid.New(), Amount: 1}},
		}, "settlements[0]"},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			test.scenario.Months = 1
			_, err := ledger.Simulate(today, known, &test.scenario)
			require.ErrorIs(t, err, ledger.ErrInvalid)
			require.Equal(t, []string{test.want}, ledger.InvalidFields(err))
		})
	}
}

func TestAnInvalidScenarioNamesEveryProblem(t *testing.T) {
	today := day(t, "2026-04-10")
	negative := money.Cents(-1)
	march := today.Month().AddMonths(-1)
	scenario := ledger.Scenario{
		Months: ledger.MaxSimulatedMonths + 1,
		Living: &negative,
		Purchases: []ledger.Purchase{
			{Amount: 1, Installments: 1, Date: today},
			{Amount: 1, Installments: 2, Date: today},
			{Amount: 1, Installments: 1, Date: march.Day(31)},
		},
		Monthly: []ledger.MonthlyFlow{
			{Amount: 1, From: today.Month()},
			{Direction: flow.Income, Amount: 1, From: today.Month(), Until: &march},
		},
		Recurring:   []ledger.RecurringChange{{Amount: 1}},
		Settlements: []ledger.PlanSettlement{{}},
	}

	require.Equal(t, []string{
		"months", "living_cents", "purchases[1]", "purchases[2]", "monthly[0]", "monthly[1]",
		"recurring[0]", "settlements[0]",
	}, ledger.InvalidFields(scenario.Check(today)))

	scenario = ledger.Scenario{Months: 1, Settlements: make([]ledger.PlanSettlement, 21)}
	require.Contains(t, ledger.InvalidFields(scenario.Check(today)), "settlements")
}

// Whatever is bought, the money that leaves is its price: no installment is lost, and
// the rest of the balance does not move.
func FuzzAPurchaseCostsItsPrice(f *testing.F) {
	f.Add(int64(10000), uint8(3), uint8(30))
	f.Add(int64(7), uint8(12), uint8(0))
	f.Fuzz(func(t *testing.T, price int64, installments, daysAhead uint8) {
		today := day(t, "2026-01-31")
		known := household(t, today)
		scenario := &ledger.Scenario{Months: ledger.MaxSimulatedMonths, Purchases: []ledger.Purchase{{
			Amount:       money.Cents(price),
			Installments: int(installments),
			Date:         calendar.DateOf(today.Time().AddDate(0, 0, int(daysAhead))),
		}}}
		if scenario.Check(today) != nil {
			t.Skip()
		}
		if scenario.Purchases[0].Date.AddMonths(int(installments)-1).Month().
			Compare(today.Month().AddMonths(ledger.MaxSimulatedMonths-1)) > 0 {
			t.Skip()
		}

		simulation, err := ledger.Simulate(today, known, scenario)

		require.NoError(t, err)
		last := ledger.MaxSimulatedMonths - 1
		require.Equal(t, money.Cents(price),
			simulation.Current.Months[last].Accumulated-simulation.Changed.Months[last].Accumulated)
	})
}

// Without the living cost, what goes on is the forecast.
func TestASimulationStartsFromTheForecast(t *testing.T) {
	today := day(t, "2026-04-10")
	known := household(t, today)
	none := money.Cents(0)

	simulation, err := ledger.Simulate(today, known, &ledger.Scenario{Months: ledger.ForecastMonths, Living: &none})

	require.NoError(t, err)
	require.Equal(t,
		ledger.NewForecast(known.Starting, today.Month(), known.Transactions, known.Recurring),
		simulation.Current.Forecast)
	require.Equal(t, simulation.Current, simulation.Changed)
}

// household has a salary of 500, and three installments of 10 left to pay, the first
// one in the current month.
func household(t *testing.T, today calendar.Date) *ledger.Known {
	t.Helper()
	plan := uuid.New()
	installments := make([]ledger.Transaction, 3)
	for index := range installments {
		installments[index] = ledger.Transaction{
			Description: "Curso", Category: category.Other, Direction: flow.Expense,
			Amount: 10, Date: today.AddMonths(index),
			ID:          uuid.New(),
			Installment: &ledger.Installment{PlanID: plan, Number: index + 1, Count: len(installments)},
		}
	}
	return &ledger.Known{
		Starting:     1000,
		Transactions: installments,
		Recurring: []ledger.Recurring{{
			ID: uuid.New(), Description: "Salário", Category: category.Other, Direction: flow.Income, Amount: 500, Day: 31,
		}},
		Living: map[calendar.Month]money.Cents{today.Month().AddMonths(-1): 100},
	}
}

func day(t *testing.T, text string) calendar.Date {
	t.Helper()
	date, err := calendar.ParseDate(text)
	require.NoError(t, err)
	return date
}
