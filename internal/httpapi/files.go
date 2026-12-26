package httpapi

import (
	"bytes"
	"context"
	"errors"
	"fmt"
	"io"
	"mime"
	"mime/multipart"
	"net/http"
	"path/filepath"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/sheet"
)

const (
	filesField      = "files"
	historyFile     = "historico.xlsx"
	sheetMediaType  = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
	attachment      = "attachment"
	maxFileNameSize = 200
	// problemSameName is read by the person.
	problemSameName = "outro arquivo deste envio tem o mesmo nome: mude um deles"
)

// FileStore keeps the entries that come from files.
type FileStore interface {
	ArchivedTransactions(ctx context.Context, owner ledger.OwnerID) ([]ledger.Transaction, error)
	// CategoryUses tells which category the owner gives to each description.
	CategoryUses(ctx context.Context, owner ledger.OwnerID) ([]ledger.CategoryUse, error)
	ImportFiles(ctx context.Context, owner ledger.OwnerID, files []ledger.ImportedFile, today calendar.Date) error
}

func (a *api) fileRoutes(mux *http.ServeMux) {
	mux.HandleFunc("GET /months/{month}/export", a.owned(a.handleExportMonth))
	mux.HandleFunc("GET /archives/export", a.owned(a.handleExportHistory))
	mux.HandleFunc("GET /archives/transactions", a.owned(a.handleArchived))
	mux.HandleFunc("POST /archives", a.owned(a.handleImport))
}

func (a *api) handleExportMonth(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	month, err := calendar.ParseMonth(r.PathValue(monthParameter))
	if err != nil {
		return ledger.ErrNotFound
	}
	transactions, err := a.store.Month(r.Context(), owner, month)
	if err != nil {
		return err
	}
	return a.writeSheet(w, r, owner, ledger.ClosingName(month), transactions)
}

func (a *api) handleExportHistory(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	transactions, err := a.store.ArchivedTransactions(r.Context(), owner)
	if err != nil {
		return err
	}
	return a.writeSheet(w, r, owner, historyFile, transactions)
}

func (a *api) handleArchived(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	transactions, err := a.store.ArchivedTransactions(r.Context(), owner)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, transactions)
	return nil
}

// handleImport archives every file of the request, or none of them.
func (a *api) handleImport(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	files, _, err := a.readFiles(r, owner)
	if err != nil {
		return err
	}
	if err := checkNames(files); err != nil {
		return err
	}
	if err := a.store.ImportFiles(r.Context(), owner, files, a.today()); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

// checkNames refuses two files with the same name: an import replaces the one
// that had its name, and the first of them would be lost.
func checkNames(files []ledger.ImportedFile) error {
	seen := make(map[string]struct{}, len(files))
	for index := range files {
		if _, isRepeated := seen[files[index].Name]; isRepeated {
			return &sheet.LineError{File: files[index].Name, Column: problemSameName}
		}
		seen[files[index].Name] = struct{}{}
	}
	return nil
}

// readFiles reads every file of the request, so that all the problems are
// reported at once. It also returns the accounts that their lines were compared with.
func (a *api) readFiles(
	r *http.Request,
	owner ledger.OwnerID,
) ([]ledger.ImportedFile, []ledger.AccountBalance, error) {
	// The whole body fits in memory: it is already limited.
	if err := r.ParseMultipartForm(maxFileBytes); err != nil { //nolint:gosec // see limitBody
		return nil, nil, fmt.Errorf("%w: %w", errInvalidBody, err)
	}
	headers := r.MultipartForm.File[filesField]
	if len(headers) == 0 {
		return nil, nil, &ledger.FieldError{Field: filesField}
	}
	categories, err := a.allCategories(r.Context(), owner)
	if err != nil {
		return nil, nil, err
	}
	uses, err := a.store.CategoryUses(r.Context(), owner)
	if err != nil {
		return nil, nil, err
	}
	accounts, err := a.store.Accounts(r.Context(), owner, a.today())
	if err != nil {
		return nil, nil, err
	}
	suggestions := ledger.NewSuggestions(uses, categories)

	files := make([]ledger.ImportedFile, 0, len(headers))
	problems := make([]error, 0, len(headers))
	for _, header := range headers {
		entries, err := readFile(header, categories, accounts, suggestions)
		problems = append(problems, err)
		files = append(files, ledger.ImportedFile{Name: fileName(header), Entries: entries})
	}
	return files, accounts, errors.Join(problems...)
}

func readFile(
	header *multipart.FileHeader,
	categories []ledger.Category,
	accounts []ledger.AccountBalance,
	suggestions *ledger.Suggestions,
) (entries []ledger.Entry, err error) {
	content, err := header.Open()
	if err != nil {
		return nil, fmt.Errorf("open file: %w", err)
	}
	defer func() { err = errors.Join(err, content.Close()) }()
	whole, err := io.ReadAll(content) // already limited, see limitBody
	if err != nil {
		return nil, fmt.Errorf("read file: %w", err)
	}
	return sheet.Read(whole, fileName(header), categories, accounts, suggestions)
}

// fileName keeps the last part of the name, cut to a sane size.
func fileName(header *multipart.FileHeader) string {
	name := []rune(filepath.Base(header.Filename))
	return string(name[:min(len(name), maxFileNameSize)])
}

func (a *api) allCategories(ctx context.Context, owner ledger.OwnerID) ([]ledger.Category, error) {
	custom, err := a.store.Categories(ctx, owner)
	if err != nil {
		return nil, err
	}
	return ledger.AllCategories(custom), nil
}

// writeSheet builds the file in memory first: a failure still becomes an error.
func (a *api) writeSheet(
	w http.ResponseWriter,
	r *http.Request,
	owner ledger.OwnerID,
	name string,
	transactions []ledger.Transaction,
) error {
	categories, err := a.allCategories(r.Context(), owner)
	if err != nil {
		return err
	}
	accounts, err := a.store.Accounts(r.Context(), owner, a.today())
	if err != nil {
		return err
	}
	var file bytes.Buffer
	if err := sheet.Write(&file, transactions, categories, accounts); err != nil {
		return err
	}
	w.Header().Set("Content-Type", sheetMediaType)
	w.Header().Set("Content-Disposition", mime.FormatMediaType(attachment, map[string]string{"filename": name}))
	if _, err := file.WriteTo(w); err != nil {
		a.logger.WithContext(r.Context()).WithError(err).Warn("file not delivered")
	}
	return nil
}
