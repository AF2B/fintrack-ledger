package sheet_test

import (
	"bytes"
	"testing"
	"time"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"
	"github.com/xuri/excelize/v2"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/sheet"
)

const fileName = "abril.xlsx"

// noSuggestions knows nothing: a line without a category stays without one.
var noSuggestions = ledger.NewSuggestions(nil, nil)

func FuzzWrittenFileReadsBack(f *testing.F) {
	f.Add("Mercado", "nota", int64(12345), uint16(45), true)
	f.Add("=1+1", "", int64(1), uint16(0), false)
	f.Add("x", "", int64(money.MaxAmount), uint16(900), false)
	f.Fuzz(func(t *testing.T, description, note string, cents int64, months uint16, income bool) {
		pets := ledger.Category{ID: category.Custom(uuid.New()), Label: "Violão"}
		first, err := calendar.ParseDate("2000-01-31")
		require.NoError(t, err)
		entry := &ledger.Entry{
			Description: printable(description), Note: printable(note), Category: pets.ID, Direction: flow.Expense,
			Amount: money.Cents(cents), Date: first.AddMonths(int(months) % 2000),
		}
		if income {
			entry.Direction = flow.Income
		}
		normalized, err := entry.Normalized()
		if err != nil {
			return
		}
		categories := ledger.AllCategories([]ledger.Category{pets})

		var file bytes.Buffer
		require.NoError(t, sheet.Write(&file, []ledger.Transaction{{Entry: *normalized}}, categories, nil))
		entries, err := sheet.Read(file.Bytes(), fileName, categories, nil, noSuggestions)

		require.NoError(t, err)
		require.Equal(t, []ledger.Entry{*normalized}, entries)
	})
}

// printable keeps what a person can type: a cell holds no control character.
func printable(text string) string {
	runes := make([]rune, 0, len(text))
	for _, letter := range text {
		if letter >= ' ' && letter < 0xD800 {
			runes = append(runes, letter)
		}
	}
	return string(runes)
}

func TestReadAcceptsFilesTypedByHand(t *testing.T) {
	file := newFile(
		t, "Lançamentos",
		[]any{"Valor", "Tipo", "Categoria", "Descrição", "Data"},
		[]any{1234.56, "Saída", "alimentação", "Mercado", "15/04/2026"},
		[]any{},
		[]any{"10", "Entrada", "Outro", "Pix", "2026-04-16"},
	)

	entries, err := sheet.Read(file.Bytes(), fileName, ledger.AllCategories(nil), nil, noSuggestions)

	require.NoError(t, err)
	require.Len(t, entries, 2)
	require.Equal(t, money.Cents(123456), entries[0].Amount)
	require.Equal(t, "2026-04-15", entries[0].Date.String())
	require.Equal(t, flow.Income, entries[1].Direction)
}

// Old versions of Excel for Mac count the days from 1904.
func TestReadFollowsTheDateSystemOfTheFile(t *testing.T) {
	for _, from1904 := range []bool{false, true} {
		file := excelize.NewFile()
		require.NoError(t, file.SetWorkbookProps(&excelize.WorkbookPropsOptions{Date1904: &from1904}))
		require.NoError(t, file.SetSheetName("Sheet1", "Lançamentos"))
		require.NoError(t, file.SetSheetRow("Lançamentos", "A1", &[]any{"Data", "Descrição", "Categoria", "Tipo", "Valor"}))
		day := time.Date(2026, time.April, 15, 0, 0, 0, 0, time.UTC)
		require.NoError(t, file.SetSheetRow("Lançamentos", "A2", &[]any{day, "Mercado", "Outro", "Saída", 1}))
		content, err := file.WriteToBuffer()
		require.NoError(t, err)

		entries, err := sheet.Read(content.Bytes(), fileName, ledger.AllCategories(nil), nil, noSuggestions)

		require.NoError(t, err)
		require.Equal(t, "2026-04-15", entries[0].Date.String())
	}
}

func TestReadReportsEveryProblem(t *testing.T) {
	file := newFile(
		t, "Lançamentos",
		[]any{"Data", "Descrição", "Categoria", "Tipo", "Valor"},
		[]any{"2026-04-01", "ok", "Outro", "Saída", 1},
		[]any{"2026-02-30", "x", "Outro", "Saída", 1},
		[]any{"2026-04-01", "", "", "?", 1.005},
	)

	_, err := sheet.Read(file.Bytes(), fileName, ledger.AllCategories(nil), nil, noSuggestions)

	require.ErrorIs(t, err, ledger.ErrInvalid)
	for _, problem := range []string{
		"line 3: Data", "line 4: Descrição", "line 4: Tipo", "line 4: Valor",
	} {
		require.ErrorContains(t, err, problem)
	}
	require.NotContains(t, err.Error(), "line 2")
}

func TestReadRefusesOtherFiles(t *testing.T) {
	tests := map[string]*bytes.Buffer{
		"not a file":     bytes.NewBufferString("x"),
		"other sheet":    newFile(t, "Plan1", []any{"Data"}),
		"missing column": newFile(t, "Lançamentos", []any{"Data"}),
		"no entries":     newFile(t, "Lançamentos", []any{"Data", "Descrição", "Categoria", "Tipo", "Valor"}),
	}
	for name, file := range tests {
		t.Run(name, func(t *testing.T) {
			_, err := sheet.Read(file.Bytes(), fileName, ledger.AllCategories(nil), nil, noSuggestions)
			require.ErrorIs(t, err, ledger.ErrInvalid)
		})
	}
}

func newFile(t *testing.T, name string, rows ...[]any) *bytes.Buffer {
	t.Helper()
	file := excelize.NewFile()
	require.NoError(t, file.SetSheetName("Sheet1", name))
	for index, row := range rows {
		cell, err := excelize.CoordinatesToCellName(1, index+1)
		require.NoError(t, err)
		require.NoError(t, file.SetSheetRow(name, cell, &row))
	}
	content, err := file.WriteToBuffer()
	require.NoError(t, err)
	return content
}

func TestTheFileNamesTheAccountOfEachEntry(t *testing.T) {
	bank := ledger.AccountBalance{ID: uuid.New(), Name: "Banco"}
	day, err := calendar.ParseDate("2026-04-10")
	require.NoError(t, err)
	entry := ledger.Entry{
		Description: "Mercado", Category: category.Other, Direction: flow.Expense, Amount: 1050, Date: day,
	}
	inBank := entry
	inBank.Account = bank.ID
	categories := ledger.AllCategories(nil)

	var file bytes.Buffer
	transactions := []ledger.Transaction{{Entry: inBank}, {Entry: entry}}
	require.NoError(t, sheet.Write(&file, transactions, categories, []ledger.AccountBalance{bank}))
	written, err := excelize.OpenReader(bytes.NewReader(file.Bytes()))
	require.NoError(t, err)
	t.Cleanup(func() { require.NoError(t, written.Close()) })
	accounts, err := written.GetCols(written.GetSheetName(0))
	require.NoError(t, err)
	require.Equal(t, []string{"Conta", "Banco"}, accounts[7][:2])

	entries, err := sheet.Read(
		file.Bytes(), fileName, categories, []ledger.AccountBalance{bank}, noSuggestions,
	)
	require.NoError(t, err)
	require.Equal(t, []ledger.Entry{inBank, entry}, entries)
}

func TestReadFindsTheAccountByName(t *testing.T) {
	current, removed := account("Itaú", false), account("Itaú", true)
	plain, old := account("Itau", false), account("Banco velho", true)
	accounts := []ledger.AccountBalance{removed, current, plain, old}

	tests := []struct {
		name string
		cell string
		want uuid.UUID
		note string
	}{
		{"same name", "Itaú", current.ID, "obs"},
		{"other case and spaces", " ITAÚ ", current.ID, "obs"},
		{"exact name before the one without accents", "itau", plain.ID, "obs"},
		{"removed account", "banco velho", old.ID, "obs"},
		{"other punctuation", "Banco-Velho", old.ID, "obs"},
		{"none", "", uuid.Nil, "obs"},
		{"unknown", "Nubank", uuid.Nil, "obs · Conta no arquivo: Nubank"},
		{"number that a bank writes", "12345-X", uuid.Nil, "obs"},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			content := "Data;Descrição;Valor;Conta;Obs\n10/04/2026;Mercado;-1;" + test.cell + ";obs\n"

			entries, err := sheet.Read(
				[]byte(content), fileName, ledger.AllCategories(nil), accounts, noSuggestions,
			)

			require.NoError(t, err)
			require.Len(t, entries, 1)
			require.Equal(t, test.want, entries[0].Account)
			require.Equal(t, test.note, entries[0].Note)
		})
	}
}

func FuzzAccountReadsBack(f *testing.F) {
	f.Add("Banco")
	f.Add("12345-X")
	f.Add("=1+1")
	f.Add("🏦")
	f.Fuzz(func(t *testing.T, name string) {
		input, err := ledger.AccountInput{Name: printable(name)}.Normalized()
		if err != nil {
			return
		}
		accounts := []ledger.AccountBalance{account("Outra conta", false), account(input.Name, false)}
		day, err := calendar.ParseDate("2026-04-10")
		require.NoError(t, err)
		written := ledger.Entry{
			Description: "x", Category: category.Other, Direction: flow.Expense, Amount: 1, Date: day,
			Account: accounts[1].ID,
		}
		categories := ledger.AllCategories(nil)

		var file bytes.Buffer
		require.NoError(t, sheet.Write(&file, []ledger.Transaction{{Entry: written}}, categories, accounts))
		entries, err := sheet.Read(file.Bytes(), fileName, categories, accounts, noSuggestions)

		require.NoError(t, err)
		if input.Name != accounts[0].Name {
			require.Equal(t, []ledger.Entry{written}, entries)
		}
	})
}

func account(name string, isRemoved bool) ledger.AccountBalance {
	return ledger.AccountBalance{Name: name, ID: uuid.New(), Removed: isRemoved}
}
