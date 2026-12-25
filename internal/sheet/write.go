package sheet

import (
	"errors"
	"fmt"
	"io"

	"github.com/google/uuid"
	"github.com/xuri/excelize/v2"

	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	defaultSheet = "Sheet1" // the one a new file is born with
	amountFormat = 4        // built-in format of Excel: #,##0.00
	dateFormat   = "yyyy-mm-dd"

	textWidth        = 28.0
	firstWideColumn  = 2
	lastEntryColumn  = 8
	lastTotalsColumn = 2
)

// styles are the identifiers a file gives to each look of a cell.
type styles struct {
	header, amount, date int
}

// names has what a person calls each category and each account.
type names struct {
	categories map[category.ID]string
	accounts   map[uuid.UUID]string
}

// Write creates a file with a sheet of entries and a sheet of totals.
//
// Parameters:
//   - output: receives the file
//   - transactions: entries, in the order to write
//   - categories: every category the entries may have, to write their names
//   - accounts: every account of the owner, removed ones included
func Write(
	output io.Writer,
	transactions []ledger.Transaction,
	categories []ledger.Category,
	accounts []ledger.AccountBalance,
) (err error) {
	file := excelize.NewFile()
	defer func() { err = errors.Join(err, file.Close()) }()

	looks, err := newStyles(file)
	if err != nil {
		return fmt.Errorf("create styles: %w", err)
	}
	if err := file.SetSheetName(defaultSheet, entriesSheet); err != nil {
		return fmt.Errorf("name sheet: %w", err)
	}
	if err := writeEntries(file, looks, transactions, namesOf(categories, accounts)); err != nil {
		return fmt.Errorf("write entries: %w", err)
	}
	if err := writeSummary(file, looks, ledger.Summarize(transactions)); err != nil {
		return fmt.Errorf("write summary: %w", err)
	}
	if err := file.Write(output); err != nil {
		return fmt.Errorf("write file: %w", err)
	}
	return nil
}

func namesOf(categories []ledger.Category, accounts []ledger.AccountBalance) names {
	known := names{
		categories: make(map[category.ID]string, len(categories)),
		accounts:   make(map[uuid.UUID]string, len(accounts)),
	}
	for _, item := range categories {
		known.categories[item.ID] = item.Label
	}
	for index := range accounts {
		known.accounts[accounts[index].ID] = accounts[index].Name
	}
	return known
}

func newStyles(file *excelize.File) (styles, error) {
	format := dateFormat
	header, headerErr := file.NewStyle(&excelize.Style{Font: &excelize.Font{Bold: true}})
	amount, amountErr := file.NewStyle(&excelize.Style{NumFmt: amountFormat})
	date, dateErr := file.NewStyle(&excelize.Style{CustomNumFmt: &format})
	return styles{header: header, amount: amount, date: date}, errors.Join(headerErr, amountErr, dateErr)
}

func writeEntries(
	file *excelize.File,
	looks styles,
	transactions []ledger.Transaction,
	known names,
) error {
	stream, err := file.NewStreamWriter(entriesSheet)
	if err != nil {
		return err
	}
	if err := stream.SetColWidth(firstWideColumn, lastEntryColumn, textWidth); err != nil {
		return err
	}
	header := headerRow(looks, headerNumber, headerDate, headerDescription,
		headerCategory, headerDirection, headerAmount, headerNote, headerAccount)
	if err := setRow(stream, firstLine, header); err != nil {
		return err
	}
	for index := range transactions {
		entry := &transactions[index].Entry
		err := setRow(stream, index+firstLine+1, []any{
			index + 1,
			excelize.Cell{StyleID: looks.date, Value: entry.Date.Time()},
			entry.Description,
			known.categories[entry.Category],
			entry.Direction.Label(),
			amountCell(looks, entry.Amount),
			entry.Note,
			known.accounts[entry.Account], // empty without an account
		})
		if err != nil {
			return err
		}
	}
	return stream.Flush()
}

func writeSummary(
	file *excelize.File,
	looks styles,
	summary ledger.Summary,
) error {
	if _, err := file.NewSheet(summarySheet); err != nil {
		return err
	}
	stream, err := file.NewStreamWriter(summarySheet)
	if err != nil {
		return err
	}
	if err := stream.SetColWidth(1, lastTotalsColumn, textWidth); err != nil {
		return err
	}
	rows := [][]any{
		headerRow(looks, "Métrica", "Valor (R$)"),
		{"Total " + flow.Income.Label() + "s", amountCell(looks, summary.Income)},
		{"Total " + flow.Expense.Label() + "s", amountCell(looks, summary.Expense)},
		{"Saldo Final", amountCell(looks, summary.Balance)},
	}
	for index, row := range rows {
		if err := setRow(stream, index+firstLine, row); err != nil {
			return err
		}
	}
	return stream.Flush()
}

func headerRow(looks styles, names ...string) []any {
	row := make([]any, len(names))
	for index, name := range names {
		row[index] = excelize.Cell{StyleID: looks.header, Value: name}
	}
	return row
}

// amountCell writes a number, so that Excel can sum it. Up to [money.MaxAmount]
// a float64 holds every cent.
func amountCell(looks styles, amount money.Cents) excelize.Cell {
	return excelize.Cell{StyleID: looks.amount, Value: float64(amount) / centsPerReal}
}

func setRow(stream *excelize.StreamWriter, line int, row []any) error {
	cell, err := excelize.CoordinatesToCellName(1, line)
	if err != nil {
		return err
	}
	return stream.SetRow(cell, row)
}
