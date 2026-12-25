package sheet_test

import (
	"bytes"
	"testing"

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

func FuzzWrittenFileReadsBack(f *testing.F) {
	f.Add("Mercado", "nota", int64(12345), uint16(45), true)
	f.Add("=1+1", "", int64(1), uint16(0), false)
	f.Add("x", "", int64(money.MaxAmount), uint16(900), false)
	f.Fuzz(func(t *testing.T, description, note string, cents int64, months uint16, income bool) {
		pets := ledger.Category{ID: category.Custom(uuid.New()), Label: "Pets"}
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
		require.NoError(t, sheet.Write(&file, []ledger.Transaction{{Entry: *normalized}}, categories))
		entries, err := sheet.Read(&file, fileName, categories)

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
	file := newFile(t, "Lançamentos",
		[]any{"Valor", "Tipo", "Categoria", "Descrição", "Data"},
		[]any{1234.56, "Saída", "alimentação", "Mercado", "15/04/2026"},
		[]any{},
		[]any{"10", "Entrada", "Outro", "Pix", "2026-04-16"},
	)

	entries, err := sheet.Read(file, fileName, ledger.AllCategories(nil))

	require.NoError(t, err)
	require.Len(t, entries, 2)
	require.Equal(t, money.Cents(123456), entries[0].Amount)
	require.Equal(t, "2026-04-15", entries[0].Date.String())
	require.Equal(t, flow.Income, entries[1].Direction)
}

func TestReadReportsEveryProblem(t *testing.T) {
	file := newFile(t, "Lançamentos",
		[]any{"Data", "Descrição", "Categoria", "Tipo", "Valor"},
		[]any{"2026-04-01", "ok", "Outro", "Saída", 1},
		[]any{"2026-02-30", "x", "Nada", "Saída", 1},
		[]any{"2026-04-01", "", "Outro", "?", 1.005},
	)

	_, err := sheet.Read(file, fileName, ledger.AllCategories(nil))

	require.ErrorIs(t, err, ledger.ErrInvalid)
	for _, problem := range []string{
		"line 3: Categoria", "line 3: Data", "line 4: Descrição", "line 4: Tipo", "line 4: Valor",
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
			_, err := sheet.Read(file, fileName, ledger.AllCategories(nil))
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
