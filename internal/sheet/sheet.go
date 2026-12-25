// Package sheet reads the spreadsheets that a person brings to the ledger and
// writes the Excel files they take from it.
package sheet

import (
	"fmt"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	entriesSheet = "Lançamentos"
	summarySheet = "Resumo"
)

// Headers of the entries, in the order they are written.
const (
	headerNumber      = "#"
	headerDate        = "Data"
	headerDescription = "Descrição"
	headerCategory    = "Categoria"
	headerDirection   = "Tipo"
	headerAmount      = "Valor"
	headerNote        = "Notas"
	headerAccount     = "Conta"
)

// centsPerReal converts to and from the unit shown in a cell.
const centsPerReal = 100

// firstLine is the number Excel gives to the first line.
const firstLine = 1

// LineError reports what a line of a file has wrong, or the whole file when the
// line is zero. It matches [ledger.ErrInvalid] and never carries the value, which
// may be personal.
type LineError struct {
	File   string `json:"file"`
	Line   int    `json:"line"`
	Column string `json:"column"`
}

// Error tells the place of the problem.
func (e *LineError) Error() string {
	return fmt.Sprintf("%v: %s line %d: %s", ledger.ErrInvalid, e.File, e.Line, e.Column)
}

// Unwrap makes the error match [ledger.ErrInvalid].
func (*LineError) Unwrap() error { return ledger.ErrInvalid }
