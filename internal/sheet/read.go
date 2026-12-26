package sheet

import (
	"errors"
	"fmt"
	"slices"
	"strings"
	"unicode"
	"unicode/utf8"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
	"github.com/AF2B/fintrack-domain/table"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// What can be wrong with a whole file, as the person reads it.
const (
	problemUnreadable = "não é uma planilha que o FinTrack consiga abrir"
	problemProtected  = "a planilha tem senha: salve uma cópia sem senha"
	problemTooLong    = "a planilha é longa demais: divida em arquivos menores"
	problemNoHeader   = "nenhuma aba tem uma coluna de data e uma de valor"
	problemNoEntries  = "a planilha não tem lançamentos"
)

const (
	// namelessEntry describes the entry of a file that has no description at all.
	namelessEntry = "Lançamento"
	// unknownCategoryNote keeps the category that the owner does not have.
	unknownCategoryNote = "Categoria no arquivo: "
	// unknownAccountNote keeps the account that the owner does not have.
	unknownAccountNote = "Conta no arquivo: "
	noteSeparator      = " · "
)

// reader holds what the lines of one sheet share.
type reader struct {
	*layout

	source      string
	categories  *categoryFinder
	accounts    *accountFinder
	suggestions *ledger.Suggestions
}

// Read returns the entries of a spreadsheet of any format that [table.Read]
// accepts, whoever made it: the columns are found by their names.
//
// Parameters:
//   - content: content of the file
//   - name: name of the file, to report its problems
//   - categories: every category of the owner, found by name
//   - accounts: every account of the owner, removed ones included, found by name
//   - suggestions: find the category of a line that names none
//
// The file is refused as a whole: the error joins one [LineError] per problem. A
// category that the owner does not have is not a problem: the entry goes to
// the category of what fits nowhere else, and its note keeps the name. The note
// also keeps the name of an unknown account, and the entry has none.
func Read(
	content []byte,
	name string,
	categories []ledger.Category,
	accounts []ledger.AccountBalance,
	suggestions *ledger.Suggestions,
) ([]ledger.Entry, error) {
	sheets, err := table.Read(content)
	if err != nil {
		return nil, &LineError{File: name, Column: fileProblem(err)}
	}
	layouts, names := chooseSheets(sheets)
	if len(layouts) == 0 {
		return nil, &LineError{File: name, Column: problemNoHeader}
	}

	knownCategories, knownAccounts := newCategoryFinder(categories), newAccountFinder(accounts)
	size := 0
	for _, found := range layouts {
		size += len(found.rows)
	}
	entries := make([]ledger.Entry, 0, size)
	problems := make([]error, 0, len(layouts))
	for index, found := range layouts {
		lines := reader{
			layout:      found,
			source:      name,
			categories:  &knownCategories,
			accounts:    &knownAccounts,
			suggestions: suggestions,
		}
		if len(layouts) > 1 {
			lines.source = fmt.Sprintf("%s (%s)", name, names[index])
		}
		read, err := lines.readAll()
		entries = append(entries, read...)
		problems = append(problems, err)
	}
	if err := errors.Join(problems...); err != nil {
		return nil, err
	}
	if len(entries) == 0 {
		return nil, &LineError{File: name, Column: problemNoEntries}
	}
	return entries, nil
}

func fileProblem(err error) string {
	switch {
	case errors.Is(err, table.ErrProtected):
		return problemProtected
	case errors.Is(err, table.ErrTooLong):
		return problemTooLong
	default:
		return problemUnreadable
	}
}

// chooseSheets returns the sheets that have entries. A file of the FinTrack has
// them in one sheet, and the others only repeat them in another way.
func chooseSheets(sheets []table.Sheet) (layouts []*layout, names []string) {
	layouts = make([]*layout, 0, len(sheets))
	names = make([]string, 0, len(sheets))
	for index := range sheets {
		found, exists := findLayout(&sheets[index])
		if !exists {
			continue
		}
		if sheets[index].Name == entriesSheet {
			return []*layout{found}, []string{entriesSheet}
		}
		layouts = append(layouts, found)
		names = append(names, sheets[index].Name)
	}
	return layouts, names
}

func (r *reader) readAll() ([]ledger.Entry, error) {
	entries := make([]ledger.Entry, 0, len(r.rows))
	var problems []error // nil on purpose: almost always empty
	for index := range r.rows {
		row := &r.rows[index]
		if !r.isEntry(row) {
			continue
		}
		entry, err := r.readEntry(row)
		if err != nil {
			problems = append(problems, err)
			continue
		}
		entries = append(entries, *entry)
	}
	return entries, errors.Join(problems...)
}

// isEntry leaves out the lines that nobody would call an entry: sums, balances,
// a header that repeats on each page and the notes of the bank at the end. Banks
// also list what moved no money, such as a waived fee.
func (r *reader) isEntry(row *table.Row) bool {
	date := r.cell(row, dateColumn).Text
	description := r.cell(row, descriptionColumn).Text

	switch {
	case date == "" && description == "":
		return false // a sum, or the number of a line that was left blank
	case slices.Equal(row.Cells, r.header.Cells):
		return false
	case r.isTotal(row):
		return false
	case r.has(categoryColumn) && r.signs != byCard:
		return true // typed by a person: anything that is missing is a mistake
	default:
		return r.movesMoney(row) && !r.isBalance(row)
	}
}

// movesMoney is true for an amount that nobody can read: the person must know
// about it.
func (r *reader) movesMoney(row *table.Row) bool {
	for _, place := range [...]column{amountColumn, creditColumn, debitColumn} {
		cell := r.cell(row, place)
		if amount, valid := r.amounts.Parse(cell); cell.Text != "" && (!valid || amount != 0) {
			return true
		}
	}
	return false
}

// isTotal recognizes the line that sums the others: it has no date.
func (r *reader) isTotal(row *table.Row) bool {
	if _, valid := r.dates.Parse(r.cell(row, dateColumn)); valid {
		return false
	}
	date := table.Fold(r.cell(row, dateColumn).Text)
	description := table.Fold(r.cell(row, descriptionColumn).Text)
	return slices.ContainsFunc(totalWords[:], func(word string) bool {
		return startsWith(date, word) || startsWith(description, word)
	})
}

// startsWith compares a whole word: "totalpass" is not a total.
func startsWith(folded, word string) bool {
	return folded == word || strings.HasPrefix(folded, word+" ")
}

// readEntry leaves in zero what it cannot read: the rules of the entry then
// report it together with everything else.
func (r *reader) readEntry(row *table.Row) (*ledger.Entry, error) {
	date, valid := r.dates.Parse(r.cell(row, dateColumn))
	if !valid {
		date = calendar.Date{}
	}
	found, note := r.categoryOf(row)
	description, note := fitted(r.descriptionOf(row), note)
	account, note := r.accountOf(row, note) // the last one: see [UnknownAccount]
	direction, amount := r.moneyOf(row, found.Income)
	entry := &ledger.Entry{
		Description: description,
		Category:    found.ID,
		Direction:   direction,
		Amount:      amount,
		Date:        date,
		Note:        note,
		Account:     account,
	}
	if r.cell(row, categoryColumn).Text == "" {
		entry.Category = r.suggestions.For(entry.Description, direction)
	}
	normalized, err := entry.Normalized()
	if err == nil {
		return normalized, nil
	}
	fields := ledger.InvalidFields(err)
	problems := make([]error, len(fields))
	for index, field := range fields {
		problems[index] = &LineError{File: r.source, Line: row.Number, Column: r.columnOf(field)}
	}
	return nil, errors.Join(problems...)
}

// descriptionOf falls back to the category, and only complains when the file has
// descriptions and this one is missing.
func (r *reader) descriptionOf(row *table.Row) string {
	description := r.cell(row, descriptionColumn).Text
	if description == "" {
		description = r.cell(row, categoryColumn).Text
	}
	if description == "" && !r.has(descriptionColumn) {
		return namelessEntry
	}
	return description
}

// fitted shortens a description that is too long. The note then keeps the whole one,
// if it fits.
func fitted(description, note string) (shortened, kept string) {
	letters := []rune(description)
	if len(letters) <= ledger.MaxDescriptionLength {
		return description, note
	}
	return string(letters[:ledger.MaxDescriptionLength]), withNote(note, description)
}

// withNote adds a text to the note of a line, unless both do not fit.
func withNote(note, added string) string {
	kept := added
	if note != "" {
		kept = note + noteSeparator + added
	}
	if utf8.RuneCountInString(kept) > ledger.MaxNoteLength {
		return note
	}
	return kept
}

// categoryOf returns the category of a line and its note. The note also keeps
// the name of a category that the owner does not have, if it fits.
func (r *reader) categoryOf(row *table.Row) (ledger.Category, string) {
	name, note := r.cell(row, categoryColumn).Text, r.cell(row, noteColumn).Text
	if name == "" {
		return r.categories.other(), note
	}
	if found, exists := r.categories.find(name); exists {
		return found, note
	}
	return r.categories.other(), withNote(note, unknownCategoryNote+name)
}

// accountOf returns the account of a line, or none, and its note. The note also
// keeps the name of an account that the owner does not have, if it fits. A bank
// writes the number of the account in every line: that is not a name to keep.
func (r *reader) accountOf(row *table.Row, note string) (account uuid.UUID, kept string) {
	name := r.cell(row, accountColumn).Text
	if name == "" {
		return uuid.Nil, note
	}
	if found, exists := r.accounts.find(name); exists {
		return found, note
	}
	if first, _ := utf8.DecodeRuneInString(name); unicode.IsDigit(first) {
		return uuid.Nil, note
	}
	return uuid.Nil, withNote(note, unknownAccountNote+name)
}

// UnknownAccount reads back the account that a note keeps because the owner does not
// have it, or nil when the note keeps none that could be created.
func UnknownAccount(note string) *ledger.UnknownAccount {
	place := strings.LastIndex(note, unknownAccountNote)
	if place < 0 {
		return nil
	}
	rest, isWhole := strings.CutSuffix(note[:place], noteSeparator)
	if place > 0 && !isWhole {
		return nil // a person wrote it in the middle of a sentence
	}
	account, err := ledger.AccountInput{Name: note[place+len(unknownAccountNote):]}.Normalized()
	if err != nil {
		return nil
	}
	return &ledger.UnknownAccount{Name: account.Name, Note: rest}
}

// moneyOf returns the direction and the amount of a line, or zero for what is
// not clear.
//
// Parameters:
//   - row: line of the entry
//   - isIncome: whether its category is only for money that comes in
func (r *reader) moneyOf(row *table.Row, isIncome bool) (flow.Direction, money.Cents) {
	amount, _ := r.amounts.Parse(r.cell(row, amountColumn))
	switch r.signs {
	case byWord:
		return worded(directionOf(r.cell(row, directionColumn)), amount)
	case byColumn:
		return r.divided(row)
	case byMinus:
		return signed(amount)
	case byCard:
		return signed(-amount)
	case bySpending:
		if isIncome {
			return flow.Income, amount
		}
		return flow.Expense, amount
	}
	return 0, 0
}

// worded accepts the minus of an expense, which the word already tells. In what
// comes in, it contradicts the word.
func worded(direction flow.Direction, amount money.Cents) (flow.Direction, money.Cents) {
	if direction == flow.Expense && amount < 0 {
		return direction, -amount
	}
	return direction, amount
}

func signed(amount money.Cents) (flow.Direction, money.Cents) {
	if amount < 0 {
		return flow.Expense, -amount
	}
	return flow.Income, amount
}

// divided reads the amount from the column that has one. The other may be empty
// or zero, but a line with both is not one entry.
func (r *reader) divided(row *table.Row) (flow.Direction, money.Cents) {
	credit, _ := r.amounts.Parse(r.cell(row, creditColumn))
	debit, _ := r.amounts.Parse(r.cell(row, debitColumn))
	switch {
	case credit != 0 && debit != 0:
		return flow.Expense, 0
	case credit != 0:
		return flow.Income, credit
	default:
		return worded(flow.Expense, debit)
	}
}

// columnOf names the column of a field as the file does.
func (r *reader) columnOf(field string) string {
	switch field {
	case "date":
		return r.nameOf(headerDate, dateColumn)
	case "description":
		return r.nameOf(headerDescription, descriptionColumn)
	case "category":
		return r.nameOf(headerCategory, categoryColumn)
	case "direction":
		return r.nameOf(headerDirection, directionColumn)
	case "note":
		return r.nameOf(headerNote, noteColumn)
	default:
		return r.nameOf(headerAmount, amountColumn, debitColumn, creditColumn)
	}
}

// nameOf returns the name of the first of the columns that the file has.
//
// Parameters:
//   - usual: name to use when the file has none of them
//   - columns: columns that may hold the field
func (r *reader) nameOf(usual string, columns ...column) string {
	for _, candidate := range columns {
		if r.has(candidate) {
			return r.names[candidate]
		}
	}
	return usual
}
