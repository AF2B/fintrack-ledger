package httpapi

import (
	"context"
	"fmt"
	"io"
	"net/http"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	receiptSuffix = "/receipt"
	receiptPath   = " /transactions/{id}" + receiptSuffix
)

// ReceiptStore keeps the files that prove the entries.
type ReceiptStore interface {
	Receipt(ctx context.Context, owner ledger.OwnerID, transaction uuid.UUID) (*ledger.Receipt, error)
	SaveReceipt(ctx context.Context, owner ledger.OwnerID, receipt *ledger.Receipt) error
	DeleteReceipt(ctx context.Context, owner ledger.OwnerID, transaction uuid.UUID) error
}

func (a *api) receiptRoutes(mux *http.ServeMux) {
	mux.HandleFunc(http.MethodGet+receiptPath, a.owned(a.handleReceipt))
	mux.HandleFunc(http.MethodPut+receiptPath, a.owned(a.handleSaveReceipt))
	mux.HandleFunc(http.MethodDelete+receiptPath, a.owned(a.handleDeleteReceipt))
}

func (a *api) handleReceipt(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	receipt, err := a.store.Receipt(r.Context(), owner, id)
	if err != nil {
		return err
	}
	format, err := receipt.Format()
	if err != nil {
		return err
	}
	w.Header().Set(contentTypeHeader, format.MediaType())
	w.Header().Set("X-Content-Type-Options", "nosniff")
	w.Header().Set("Cache-Control", "private, no-store")
	// Only a picture or a PDF gets here, and the browser is told not to guess.
	if _, err := w.Write(receipt.Content); err != nil { //nolint:gosec // G705: see the line above
		a.logger.WithContext(r.Context()).WithError(err).Warn("receipt not delivered")
	}
	return nil
}

func (a *api) handleSaveReceipt(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	content, err := io.ReadAll(r.Body) // already limited, see limitBody
	if err != nil {
		return fmt.Errorf("%w: %w", errInvalidBody, err)
	}
	receipt := ledger.Receipt{TransactionID: id, Content: content}
	if _, err := receipt.Format(); err != nil {
		return err
	}
	if err := a.store.SaveReceipt(r.Context(), owner, &receipt); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDeleteReceipt(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeleteReceipt(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func isReceipt(path string) bool {
	return strings.HasSuffix(path, receiptSuffix)
}
