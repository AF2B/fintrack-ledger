package ledger_test

import (
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestReviewFindsWhatIsRepeated(t *testing.T) {
	const april, may = "2026-04-10", "2026-05-02"
	stored := []ledger.Transaction{
		{Entry: spent(t, "Café", 500, april)},
		{Entry: spent(t, "Feira do sábado", 9000, april)},
		{Entry: spent(t, "Aluguel", 100, may), Archived: true},
	}
	first := ledger.ImportedFile{Entries: []ledger.Entry{
		spent(t, "Livro", 700, may),
		spent(t, "Outro café", 500, april),
		spent(t, "CAFE 123", 500, april),
		spent(t, "COMPRA HORTIFRUTI", 9000, april),
		spent(t, "Café", 501, april),
	}}
	second := ledger.ImportedFile{Entries: []ledger.Entry{
		spent(t, "Livro", 700, may),
		spent(t, "Café", 500, april),
		spent(t, "Café", 500, april),
		spent(t, "Café", 500, april),
	}}

	reviewed := ledger.ReviewFiles([]ledger.ImportedFile{first, second}, stored, nil)

	type line struct {
		description, repeats string
		closed               bool
	}
	lines := make([]line, 0, len(reviewed))
	for _, entry := range reviewed {
		lines = append(lines, line{entry.Description, entry.Repeats, entry.Closed})
	}
	require.Equal(t, []line{
		{"Outro café", "", false}, // the only stored one is the line below
		{"CAFE 123", "Café", false},
		{"COMPRA HORTIFRUTI", "Feira do sábado", false},
		{"Café", "", false},
		{"Café", "Café", false},
		{"Café", "Outro café", false}, // came in the first file
		{"Café", "", false},
		{"Livro", "", true},
		{"Livro", "Livro", true},
	}, lines)
}

func TestReviewTellsIncomeFromExpense(t *testing.T) {
	refund := spent(t, "Loja", 500, "2026-04-10")
	refund.Direction = flow.Income

	reviewed := ledger.ReviewFiles(
		[]ledger.ImportedFile{{Entries: []ledger.Entry{refund}}},
		[]ledger.Transaction{{Entry: spent(t, "Loja", 500, "2026-04-10")}},
		nil,
	)

	require.Empty(t, reviewed[0].Repeats)
}

// Importing a file and reviewing it again finds every line repeated, whatever is
// in it, and nothing is lost on the way.
func FuzzReviewedAgainEverythingIsRepeated(f *testing.F) {
	f.Add([]byte{1, 1, 2, 3, 3, 3})
	f.Add([]byte{})
	f.Fuzz(func(t *testing.T, seeds []byte) {
		names := [...]string{"Café", "CAFE 2", "Feira"}
		file := ledger.ImportedFile{Entries: make([]ledger.Entry, 0, len(seeds))}
		stored := make([]ledger.Transaction, 0, len(seeds))
		var total money.Cents
		for _, seed := range seeds {
			entry := spent(t, names[int(seed)%len(names)], money.Cents(seed%4)+1, "2026-04-10")
			file.Entries = append(file.Entries, entry)
			stored = append(stored, ledger.Transaction{Entry: entry})
			total += entry.Amount
		}

		alone := ledger.ReviewFiles([]ledger.ImportedFile{file}, nil, nil)
		for index := range alone {
			require.Empty(t, alone[index].Repeats, "a file never repeats itself")
			total -= alone[index].Amount
		}
		require.Zero(t, total)
		repeated := ledger.ReviewFiles([]ledger.ImportedFile{file}, stored, nil)
		for index := range repeated {
			require.NotEmpty(t, repeated[index].Repeats)
		}
	})
}

func spent(t *testing.T, description string, amount money.Cents, day string) ledger.Entry {
	t.Helper()
	return ledger.Entry{
		Description: description, Category: category.Other, Direction: flow.Expense, Amount: amount, Date: date(t, day),
	}
}

func TestEntriesOfDifferentAccountsAreNotTheSame(t *testing.T) {
	bank, card := uuid.New(), uuid.New()
	in := func(account uuid.UUID) ledger.Transaction {
		stored := transaction(t, "Mercado", "alimentacao", flow.Expense, 5000, "2026-04-10")
		stored.Account = account
		return stored
	}
	tests := []struct {
		name         string
		file, stored uuid.UUID
		repeats      string
	}{
		{"same account", bank, bank, "Mercado"},
		{"another account", card, bank, ""},
		{"file without an account", uuid.Nil, bank, "Mercado"},
		{"recorded without an account", card, uuid.Nil, "Mercado"},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			files := []ledger.ImportedFile{{Name: "a.csv", Entries: []ledger.Entry{in(test.file).Entry}}}
			reviewed := ledger.ReviewFiles(files, []ledger.Transaction{in(test.stored)}, nil)
			require.Equal(t, test.repeats, reviewed[0].Repeats)
		})
	}
}

func TestAPurchaseWithACouponIsRecordedLaterByTheBank(t *testing.T) {
	purchase := func(day string, hasCoupon bool) ledger.Transaction {
		return ledger.Transaction{Entry: spent(t, "Feira "+day, 9000, day), HasCoupon: hasCoupon}
	}
	stored := []ledger.Transaction{
		purchase("2026-04-30", true), purchase("2026-05-01", true), purchase("2026-05-08", false),
	}
	tests := []struct {
		name  string
		lines []string
		want  []string
	}{
		{"two days later, the closest one", []string{"2026-05-02"}, []string{"Feira 2026-05-01"}},
		{"each purchase only once", []string{"2026-05-02", "2026-05-03"}, []string{"Feira 2026-05-01", "Feira 2026-04-30"}},
		{"too far", []string{"2026-05-05"}, []string{""}},
		{"without a coupon, only the same day", []string{"2026-05-09"}, []string{""}},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			file := ledger.ImportedFile{}
			for _, day := range test.lines {
				file.Entries = append(file.Entries, spent(t, "COMPRA CARTAO", 9000, day))
			}
			reviewed := ledger.ReviewFiles([]ledger.ImportedFile{file}, stored, nil)
			repeats := make([]string, len(reviewed))
			for index := range reviewed {
				repeats[index] = reviewed[index].Repeats
			}
			require.Equal(t, test.want, repeats)
		})
	}
}
