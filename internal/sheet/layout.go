package sheet

import (
	"slices"
	"strings"

	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/table"
)

// maxHeaderSearch is how many lines may come before the header: banks write the
// name, the account and the period there.
const maxHeaderSearch = 40

// cardColumns are the names in the statement of a card. No other statement uses
// them together.
const cardColumns = "date title amount"

// cardNumberColumn is where a statement keeps the last digits of the card.
const cardNumberColumn = "final do cartao"

// foreignMark is in the name of a column in dollars, which some cards write next
// to the one in reais.
const foreignMark = "US$"

// absent is the position of a column that the file does not have.
const absent = -1

// layout tells where a sheet keeps each thing, and how it writes it.
type layout struct {
	positions [columnCount]int
	names     [columnCount]string // as the file writes them, to report a problem
	header    table.Row
	rows      []table.Row // after the header

	dates   table.Dates
	amounts table.Amounts
	signs   signs
}

// signs is the closed set of ways a sheet tells the direction of an entry.
type signs uint8

const (
	// byWord has a column that says it.
	byWord signs = iota + 1
	// byColumn has one column for what comes in and another for what goes out.
	byColumn
	// byMinus writes what goes out as negative.
	byMinus
	// byCard is the statement of a credit card: what was spent is positive.
	byCard
	// bySpending has only positive amounts and nothing that tells the direction.
	bySpending
)

// findLayout looks for the header of a sheet: the first line that names a date
// and an amount. False means that the sheet has no entries.
func findLayout(sheet *table.Sheet) (*layout, bool) {
	for index := range sheet.Rows[:min(len(sheet.Rows), maxHeaderSearch)] {
		found := &layout{header: sheet.Rows[index]}
		if found.readHeader() {
			found.rows = sheet.Rows[index+1:]
			found.learn(sheet)
			return found, true
		}
	}
	return nil, false
}

func (l *layout) readHeader() bool {
	folded := make([]string, len(l.header.Cells))
	for position, cell := range l.header.Cells {
		if strings.Contains(cell.Text, foreignMark) {
			continue // no name: nothing finds it
		}
		folded[position] = table.Fold(cell.Text)
	}
	for wanted, names := range columnNames {
		l.positions[wanted] = absent
		for _, name := range names {
			if position := slices.Index(folded, name); position != absent {
				l.positions[wanted] = position
				l.names[wanted] = l.header.Cells[position].Text
				break
			}
		}
	}
	return l.has(dateColumn) && (l.has(amountColumn) || l.has(creditColumn) || l.has(debitColumn))
}

// learn finds out from the whole sheet what one line does not tell.
func (l *layout) learn(sheet *table.Sheet) {
	l.dates = sheet.DatesOf(l.positions[dateColumn])
	l.amounts = sheet.AmountsOf(
		l.positions[amountColumn], l.positions[creditColumn], l.positions[debitColumn])

	switch {
	case !l.has(amountColumn):
		l.signs = byColumn
	case l.saysDirection():
		l.signs = byWord
	case l.isCard():
		l.signs = byCard
	case l.hasNegative():
		l.signs = byMinus
	case l.has(directionColumn):
		l.signs = byWord // no word is known, so every line reports it
	default:
		l.signs = bySpending
	}
}

func (l *layout) has(wanted column) bool { return l.positions[wanted] != absent }

func (l *layout) cell(row *table.Row, wanted column) table.Cell {
	return row.Cell(l.positions[wanted])
}

// saysDirection tells whether the column of the direction has at least one. Some
// banks use the same name for something else, such as "PIX" or "TED".
func (l *layout) saysDirection() bool {
	return l.has(directionColumn) && slices.ContainsFunc(l.rows, func(row table.Row) bool {
		return directionOf(l.cell(&row, directionColumn)) != 0
	})
}

// isCard recognizes the statement of a card by the names of its columns.
func (l *layout) isCard() bool {
	names := []string{l.names[dateColumn], l.names[descriptionColumn], l.names[amountColumn]}
	return strings.Join(names, " ") == cardColumns ||
		slices.ContainsFunc(l.header.Cells, func(cell table.Cell) bool {
			return table.Fold(cell.Text) == cardNumberColumn
		})
}

func (l *layout) hasNegative() bool {
	return slices.ContainsFunc(l.rows, func(row table.Row) bool {
		amount, valid := l.amounts.Parse(l.cell(&row, amountColumn))
		return valid && amount < 0
	})
}

// directionOf returns zero, which no entry accepts, for what names no direction.
func directionOf(cell table.Cell) flow.Direction {
	return directionWords[table.Fold(cell.Text)]
}
