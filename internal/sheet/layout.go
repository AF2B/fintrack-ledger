package sheet

import (
	"slices"
	"strings"

	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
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
	case l.balanceRises(sheet):
		l.signs = byMinus // it would have one, had anything gone out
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

// hasNegative only looks at entries: a list of expenses may end with a negative sum.
func (l *layout) hasNegative() bool {
	return slices.ContainsFunc(l.rows, func(row table.Row) bool {
		if _, hasDate := l.dates.Parse(l.cell(&row, dateColumn)); !hasDate || l.isBalance(&row) {
			return false
		}
		amount, valid := l.amounts.Parse(l.cell(&row, amountColumn))
		return valid && amount < 0
	})
}

// isBalance recognizes the line where a bank tells the balance, among the entries.
func (l *layout) isBalance(row *table.Row) bool {
	return balanceWords[table.Fold(l.cell(row, descriptionColumn).Text)]
}

// balanceRises tells whether each amount was added to the balance of the line
// before, or of the line after when the newest comes first. False when the sheet
// has no balance, or when it could also have been taken away.
func (l *layout) balanceRises(sheet *table.Sheet) bool {
	if !l.has(balanceColumn) {
		return false
	}
	balances := sheet.AmountsOf(l.positions[balanceColumn])
	lines := make([]balanced, 0, len(l.rows))
	for index := range l.rows {
		// A line without an amount, such as the balance of before, adds nothing.
		amount, _ := l.amounts.Parse(l.cell(&l.rows[index], amountColumn))
		if balance, valid := balances.Parse(l.cell(&l.rows[index], balanceColumn)); valid {
			lines = append(lines, balanced{amount: amount, balance: balance})
		}
	}
	oldestFirst := follows(lines, func(before, after balanced) (balance, change money.Cents) {
		return after.balance - before.balance, after.amount
	})
	newestFirst := follows(lines, func(before, after balanced) (balance, change money.Cents) {
		return before.balance - after.balance, before.amount
	})
	return (oldestFirst.rises || newestFirst.rises) && !oldestFirst.falls && !newestFirst.falls
}

// balanced is a line with the balance that it left.
type balanced struct{ amount, balance money.Cents }

// trend tells what every line of a sheet did to the balance.
type trend struct{ rises, falls bool }

// follows compares each line with the next one.
//
// Parameters:
//   - lines: lines in the order of the sheet
//   - compare: how much the balance changed, and the amount that should explain it
func follows(
	lines []balanced,
	compare func(before, after balanced) (balance, change money.Cents),
) trend {
	hasChange := false
	found := trend{rises: true, falls: true}
	for index := 1; index < len(lines); index++ {
		balance, change := compare(lines[index-1], lines[index])
		hasChange = hasChange || change != 0
		found.rises = found.rises && balance == change
		found.falls = found.falls && balance == -change
	}
	return trend{rises: hasChange && found.rises, falls: hasChange && found.falls}
}

// directionOf returns zero, which no entry accepts, for what names no direction.
func directionOf(cell table.Cell) flow.Direction {
	return directionWords[table.Fold(cell.Text)]
}
