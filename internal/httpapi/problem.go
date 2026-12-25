package httpapi

import (
	"encoding/json"
	"errors"
	"net/http"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/logging"
)

const (
	contentTypeHeader  = "Content-Type"
	jsonContentType    = "application/json"
	problemContentType = "application/problem+json"
)

// problem is an error the client may see. The code is stable: clients compare
// it, and never the title. Internal details stay in the log.
type problem struct {
	status int
	code   string
	title  string
}

var (
	internalError   = problem{http.StatusInternalServerError, "internal_error", "Something went wrong"}
	unavailable     = problem{http.StatusServiceUnavailable, "unavailable", "The service is not ready"}
	unauthenticated = problem{http.StatusUnauthorized, "unauthenticated", "The request has no owner"}
	notFound        = problem{http.StatusNotFound, "not_found", "The resource does not exist"}
	duplicate       = problem{http.StatusConflict, "duplicate", "The resource already exists"}
	nothingAhead    = problem{http.StatusConflict, "nothing_ahead", "The plan has no installment ahead"}
	monthClosed     = problem{http.StatusConflict, "month_closed", "The month is closed"}
	monthEmpty      = problem{http.StatusConflict, "month_empty", "The month has no entries"}
	invalidRequest  = problem{http.StatusBadRequest, "invalid_request", "The request cannot be read"}
	invalidValue    = problem{http.StatusUnprocessableEntity, "invalid_value", "Some values are not valid"}
	tooLarge        = problem{http.StatusRequestEntityTooLarge, "too_large", "The request is too large"}
)

// problemBody is the RFC 9457 representation of a problem.
type problemBody struct {
	Title     string `json:"title"`
	Status    int    `json:"status"`
	Code      string `json:"code"`
	RequestID string `json:"request_id"`
	// Fields names the invalid fields of the input, when there are any.
	Fields []string `json:"fields,omitempty"`
}

// writeError answers the error of a handler. What no rule explains is a failure
// of the service: it goes to the log, never to the client.
func (a *api) writeError(w http.ResponseWriter, r *http.Request, cause error) {
	known := classify(cause)
	if known == internalError {
		a.logger.WithContext(r.Context()).WithError(cause).Error("request failed")
	}
	a.writeProblem(w, r, known, invalidFields(cause)...)
}

func classify(cause error) problem {
	var tooManyBytes *http.MaxBytesError
	switch {
	case errors.As(cause, &tooManyBytes):
		return tooLarge
	case errors.Is(cause, errInvalidBody), errors.Is(cause, errInvalidQuery):
		return invalidRequest
	case errors.Is(cause, ledger.ErrNotFound):
		return notFound
	case errors.Is(cause, ledger.ErrDuplicate):
		return duplicate
	case errors.Is(cause, ledger.ErrNothingAhead):
		return nothingAhead
	case errors.Is(cause, ledger.ErrMonthClosed):
		return monthClosed
	case errors.Is(cause, ledger.ErrNothingToSave):
		return monthEmpty
	case errors.Is(cause, ledger.ErrInvalid):
		return invalidValue
	default:
		return internalError
	}
}

// invalidFields collects the field of every joined [ledger.FieldError].
func invalidFields(cause error) []string {
	if joined, isJoined := cause.(interface{ Unwrap() []error }); isJoined { //nolint:errorlint // walks the tree
		members := joined.Unwrap()
		fields := make([]string, 0, len(members))
		for _, member := range members {
			fields = append(fields, invalidFields(member)...)
		}
		return fields
	}
	if invalid, isField := errors.AsType[*ledger.FieldError](cause); isField {
		return []string{invalid.Field}
	}
	return nil
}

func (a *api) writeProblem(
	w http.ResponseWriter,
	r *http.Request,
	cause problem,
	fields ...string,
) {
	w.Header().Set(contentTypeHeader, problemContentType)
	a.writeBody(w, r, cause.status, problemBody{
		Title:     cause.title,
		Status:    cause.status,
		Code:      cause.code,
		RequestID: logging.RequestID(r.Context()),
		Fields:    fields,
	})
}

func (a *api) writeJSON(
	w http.ResponseWriter,
	r *http.Request,
	status int,
	body any,
) {
	w.Header().Set(contentTypeHeader, jsonContentType)
	a.writeBody(w, r, status, body)
}

func (a *api) writeBody(
	w http.ResponseWriter,
	r *http.Request,
	status int,
	body any,
) {
	w.WriteHeader(status)
	if err := json.NewEncoder(w).Encode(body); err != nil {
		a.logger.WithContext(r.Context()).WithError(err).Warn("response not written")
	}
}
