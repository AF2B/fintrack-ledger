package sheet

import (
	"errors"
	"fmt"
	"io"
	"math"
	"strconv"
	"strings"
	"time"

	"github.com/xuri/excelize/v2"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	// maxUnzippedBytes stops a small file that expands without limit.
	maxUnzippedBytes = 64 << 20
	maxLines         = 20_000
	// defaultLineCapacity fits a month of entries.
	defaultLineCapacity = 128

	brazilianDate = "02/01/2006"
	// centTolerance accepts the noise a float64 adds to a decimal amount.
	centTolerance = 1e-3
)

// fieldColumns tells the column of each field of an entry.
var fieldColumns = map[string]string{
	"description":  headerDescription,
	"note":         headerNote,
	"category":     headerCategory,
	"direction":    headerDirection,
	"amount_cents": headerAmount,
	"date":         headerDate,
}

// reader holds what the lines of one file share.
type reader struct {
	file string
	// from1904 tells that the days are counted from 1904, not from 1900.
	from1904   bool
	columns    map[string]int
	categories map[string]category.ID
}

// Read returns the entries of a file.
//
// Parameters:
//   - input: content of the file
//   - name: name of the file, to report its problems
//   - categories: every category of the owner, found by name
//
// The file is refused as a whole: the error joins one [LineError] per problem.
func Read(
	input io.Reader,
	name string,
	categories []ledger.Category,
) (entries []ledger.Entry, err error) {
	file, err := excelize.OpenReader(input, excelize.Options{
		RawCellValue:   true,
		UnzipSizeLimit: maxUnzippedBytes,
	})
	if err != nil {
		return nil, &LineError{File: name, Column: entriesSheet}
	}
	defer func() { err = errors.Join(err, file.Close()) }()

	rows, err := file.Rows(entriesSheet)
	if err != nil {
		return nil, &LineError{File: name, Column: entriesSheet}
	}
	defer func() { err = errors.Join(err, rows.Close()) }()

	properties, err := file.GetWorkbookProps()
	if err != nil {
		return nil, fmt.Errorf("read workbook properties: %w", err)
	}
	lines := newReader(name, categories)
	lines.from1904 = properties.Date1904 != nil && *properties.Date1904
	return lines.readAll(rows)
}

func newReader(name string, categories []ledger.Category) *reader {
	byLabel := make(map[string]category.ID, len(categories))
	for _, known := range categories {
		label := strings.ToLower(known.Label)
		// A removed category gives way to a current one with the same name.
		if _, taken := byLabel[label]; !taken || !known.Removed {
			byLabel[label] = known.ID
		}
	}
	return &reader{file: name, categories: byLabel}
}

func (r *reader) readAll(rows *excelize.Rows) ([]ledger.Entry, error) {
	entries := make([]ledger.Entry, 0, defaultLineCapacity)
	var problems []error // nil on purpose: almost always empty

	for line := firstLine; rows.Next(); line++ {
		if line > maxLines {
			return nil, &LineError{File: r.file, Line: line, Column: entriesSheet}
		}
		cells, err := rows.Columns()
		if err != nil {
			return nil, fmt.Errorf("read line %d: %w", line, err)
		}
		entry, err := r.readLine(cells, line)
		switch {
		case err != nil && line == firstLine:
			return nil, err // without the columns, every line would look wrong
		case err != nil:
			problems = append(problems, err)
		case entry != nil:
			entries = append(entries, *entry)
		}
	}

	if err := errors.Join(append(problems, rows.Error())...); err != nil {
		return nil, err
	}
	if len(entries) == 0 {
		return nil, &LineError{File: r.file, Line: firstLine, Column: entriesSheet}
	}
	return entries, nil
}

// readLine returns the entry of a line, or nil when the line has none.
func (r *reader) readLine(cells []string, line int) (*ledger.Entry, error) {
	switch {
	case line == firstLine:
		return nil, r.readHeader(cells)
	case r.isBlank(cells):
		return nil, nil //nolint:nilnil // a blank line is neither an entry nor a problem
	default:
		return r.readEntry(cells, line)
	}
}

func (r *reader) readHeader(cells []string) error {
	r.columns = make(map[string]int, len(cells))
	for index, cell := range cells {
		r.columns[strings.TrimSpace(cell)] = index
	}
	var missing []error // nil on purpose: almost always empty
	for _, header := range []string{headerDate, headerDescription, headerCategory, headerDirection, headerAmount} {
		if _, exists := r.columns[header]; !exists {
			missing = append(missing, &LineError{File: r.file, Line: firstLine, Column: header})
		}
	}
	return errors.Join(missing...)
}

// isBlank ignores the number of the line, which people leave behind.
func (r *reader) isBlank(cells []string) bool {
	return r.cell(cells, headerDate) == "" &&
		r.cell(cells, headerDescription) == "" &&
		r.cell(cells, headerAmount) == ""
}

// readEntry leaves in zero what it cannot read: the rules of the entry then
// report it together with everything else.
func (r *reader) readEntry(cells []string, line int) (*ledger.Entry, error) {
	direction, _ := flow.ParseLabel(r.cell(cells, headerDirection)) //nolint:errcheck // zero is reported below
	entry := &ledger.Entry{
		Description: r.cell(cells, headerDescription),
		Category:    r.categories[strings.ToLower(r.cell(cells, headerCategory))],
		Direction:   direction,
		Amount:      parseAmount(r.cell(cells, headerAmount)),
		Date:        parseDate(r.cell(cells, headerDate), r.from1904),
		Note:        r.cell(cells, headerNote),
	}
	normalized, err := entry.Normalized()
	if err == nil {
		return normalized, nil
	}
	fields := ledger.InvalidFields(err)
	problems := make([]error, len(fields))
	for index, field := range fields {
		problems[index] = &LineError{File: r.file, Line: line, Column: fieldColumns[field]}
	}
	return nil, errors.Join(problems...)
}

// cell returns a trimmed cell. Trailing empty cells are absent from a line.
func (r *reader) cell(cells []string, header string) string {
	index, exists := r.columns[header]
	if !exists || index >= len(cells) {
		return ""
	}
	return strings.TrimSpace(cells[index])
}

// parseAmount returns zero, which no entry accepts, for what is not a whole
// number of cents.
func parseAmount(text string) money.Cents {
	reais, err := strconv.ParseFloat(text, 64)
	if err != nil {
		return 0
	}
	cents := math.Round(reais * centsPerReal)
	if math.IsNaN(cents) || math.Abs(cents) > float64(money.MaxAmount) ||
		math.Abs(reais*centsPerReal-cents) > centTolerance {
		return 0
	}
	return money.Cents(cents)
}

// parseDate accepts a date of Excel, "2026-04-15" and "15/04/2026". It returns
// zero, which no entry accepts, for anything else.
//
// Parameters:
//   - text: content of the cell
//   - from1904: date system of the file, which only a date of Excel follows
func parseDate(text string, from1904 bool) calendar.Date {
	if date, err := calendar.ParseDate(text); err == nil {
		return date
	}
	if instant, err := time.Parse(brazilianDate, text); err == nil {
		return checkedDate(instant)
	}
	serial, err := strconv.ParseFloat(text, 64)
	if err != nil {
		return calendar.Date{}
	}
	instant, err := excelize.ExcelDateToTime(serial, from1904)
	if err != nil {
		return calendar.Date{}
	}
	return checkedDate(instant)
}

// checkedDate applies the limits of [calendar.ParseDate].
func checkedDate(instant time.Time) calendar.Date {
	date, err := calendar.ParseDate(instant.Format(time.DateOnly))
	if err != nil {
		return calendar.Date{}
	}
	return date
}
