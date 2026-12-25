package httpapi_test

import (
	"bytes"
	"encoding/json"
	"io"
	"net/http"
	"net/http/httptest"
	"os"
	"strings"
	"testing"

	"github.com/google/uuid"
	"github.com/jackc/pgx/v5/pgxpool"
	"github.com/sirupsen/logrus"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"

	"github.com/AF2B/fintrack-ledger/internal/httpapi"
	"github.com/AF2B/fintrack-ledger/internal/logging"
	"github.com/AF2B/fintrack-ledger/internal/postgres"
)

const (
	testDatabaseKey = "TEST_DATABASE_URL"
	today           = "2026-04-15"
)

// person talks to the whole service, database included, as one owner.
type person struct {
	t       *testing.T
	handler http.Handler
	owner   string
}

// newPerson skips the test without a database: see make test-integration.
func newPerson(t *testing.T) person {
	t.Helper()
	url := os.Getenv(testDatabaseKey)
	if url == "" {
		t.Skipf("%s is not set: run make test-integration", testDatabaseKey)
	}
	pool, err := pgxpool.New(t.Context(), url)
	require.NoError(t, err)
	t.Cleanup(pool.Close)
	require.NoError(t, postgres.Migrate(pool))

	day, err := calendar.ParseDate(today)
	require.NoError(t, err)
	return person{
		t: t,
		handler: httpapi.New(httpapi.Dependencies{
			Logger:   logging.New(io.Discard, logrus.ErrorLevel),
			Observer: &fakeObserver{},
			Database: pool,
			Store:    postgres.NewStore(pool),
			Today:    func() calendar.Date { return day },
		}),
		owner: uuid.NewString(),
	}
}

// another returns a second owner of the same service.
func (p person) another() person {
	p.owner = uuid.NewString()
	return p
}

// call sends a request and checks the status. A nil body sends none.
func (p person) call(method, path string, body any, wantStatus int) []byte {
	p.t.Helper()
	return p.callOnce(method, path, "", body, wantStatus)
}

// callOnce is call with a key that names the request. An empty one sends none.
func (p person) callOnce(method, path, key string, body any, wantStatus int) []byte {
	p.t.Helper()
	var content bytes.Buffer
	if body != nil {
		require.NoError(p.t, json.NewEncoder(&content).Encode(body))
	}
	request := httptest.NewRequestWithContext(p.t.Context(), method, path, &content)
	request.Header.Set("X-Owner-ID", p.owner)
	if key != "" {
		request.Header.Set("Idempotency-Key", key)
	}
	recorder := httptest.NewRecorder()
	p.handler.ServeHTTP(recorder, request)
	require.Equal(p.t, wantStatus, recorder.Code, recorder.Body.String())
	return recorder.Body.Bytes()
}

type object = map[string]any

func entry(description, category, direction string, amount int, date string) object {
	return object{
		"description": description, "category": category, "direction": direction,
		"amount_cents": amount, "date": date, "note": "",
	}
}

type monthBody struct {
	Count        int
	Closed       bool
	Transactions []struct {
		ID          string
		Description string
		Amount      int `json:"amount_cents"`
		Date        string
		Installment *struct {
			PlanID string `json:"plan_id"`
			Number int
			Count  int
		}
	}
	Summary struct {
		Balance int `json:"balance_cents"`
	}
}

func (p person) month(query string) monthBody {
	p.t.Helper()
	return read[monthBody](p.t, p.call(http.MethodGet, "/transactions?month="+query, nil, http.StatusOK))
}

func read[T any](t *testing.T, content []byte) T {
	t.Helper()
	var body T
	require.NoError(t, json.Unmarshal(content, &body))
	return body
}

func TestTransactionLifeCycle(t *testing.T) {
	person := newPerson(t)

	person.call(http.MethodPost, "/transactions", entry("Salário", "outro", "entrada", 500000, "2026-04-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry(" Mercado ", "alimentacao", "saida", 30000, "2026-04-30"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("Maio", "outro", "saida", 1, "2026-05-01"), http.StatusCreated)

	april := person.month("2026-04")
	require.Equal(t, 2, april.Count)
	require.Equal(t, 470000, april.Summary.Balance)
	require.Equal(t, "Mercado", april.Transactions[1].Description)

	market := "/transactions/" + april.Transactions[1].ID
	person.call(http.MethodPut, market, entry("Feira", "alimentacao", "saida", 20000, "2026-04-29"), http.StatusNoContent)
	filtered := person.month("2026-04&search=FEI&direction=saida")
	require.Len(t, filtered.Transactions, 1)
	require.Equal(t, 480000, filtered.Summary.Balance)

	person.call(http.MethodDelete, market, nil, http.StatusNoContent)
	person.call(http.MethodDelete, market, nil, http.StatusNotFound)
	require.Equal(t, 1, person.month("2026-04").Count)

	person.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
	require.Zero(t, person.month("2026-04").Count)
}

func TestOwnersNeverSeeEachOther(t *testing.T) {
	first := newPerson(t)
	second := first.another()
	first.call(http.MethodPost, "/transactions", entry("Salário", "outro", "entrada", 1, today), http.StatusCreated)
	path := "/transactions/" + first.month("2026-04").Transactions[0].ID

	require.Zero(t, second.month("2026-04").Count)
	second.call(http.MethodPut, path, entry("x", "outro", "saida", 1, today), http.StatusNotFound)
	second.call(http.MethodDelete, path, nil, http.StatusNotFound)
	second.call(http.MethodDelete, "/transactions", nil, http.StatusNoContent)
	require.Equal(t, 1, first.month("2026-04").Count)
}

func TestMonthsAlwaysHasTheCurrentAndTheNextOne(t *testing.T) {
	person := newPerson(t)
	require.JSONEq(t, `{"current":"2026-04","months":["2026-05","2026-04"]}`,
		string(person.call(http.MethodGet, "/months", nil, http.StatusOK)))

	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, "2026-06-01"), http.StatusCreated)
	person.call(http.MethodPost, "/transactions", entry("x", "outro", "saida", 1, "2025-12-01"), http.StatusCreated)
	require.JSONEq(t, `{"current":"2026-04","months":["2026-06","2026-05","2026-04","2025-12"]}`,
		string(person.call(http.MethodGet, "/months", nil, http.StatusOK)))
}

func TestInvalidRequests(t *testing.T) {
	person := newPerson(t)

	person.call(http.MethodGet, "/transactions", nil, http.StatusBadRequest)
	person.call(http.MethodGet, "/transactions?month=2026-04&direction=x", nil, http.StatusBadRequest)
	person.call(http.MethodPost, "/transactions", object{"unknown": 1}, http.StatusBadRequest)
	person.call(http.MethodPost, "/transactions", entry("x", "nope", "saida", 1, today), http.StatusBadRequest)
	person.call(http.MethodPost, "/transactions", strings.Repeat("x", 2<<20), http.StatusRequestEntityTooLarge)
	person.call(http.MethodDelete, "/transactions/nope", nil, http.StatusNotFound)

	body := read[struct{ Fields []string }](t, person.call(
		http.MethodPost, "/transactions", entry(" ", "outro", "saida", 0, today), http.StatusUnprocessableEntity,
	))
	require.Equal(t, []string{"description", "amount_cents"}, body.Fields)

	person.owner = ""
	person.call(http.MethodGet, "/months", nil, http.StatusUnauthorized)
}

// The database has no way to keep the NUL character.
func TestNULCharacterIsAnInvalidValue(t *testing.T) {
	person := newPerson(t)
	noted := entry("x", "outro", "saida", 1, today)
	noted["note"] = "a\x00b"

	for path, body := range map[string]object{
		"/transactions": entry("a\x00b", "outro", "saida", 1, today),
		"/recurring":    recurringEntry("a\x00b", 1, 1),
	} {
		refused := read[struct{ Fields []string }](t,
			person.call(http.MethodPost, path, body, http.StatusUnprocessableEntity))
		require.Equal(t, []string{"description"}, refused.Fields)
	}
	person.call(http.MethodPost, "/transactions", noted, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/categories", object{"label": "a\x00b"}, http.StatusUnprocessableEntity)
	person.call(http.MethodPost, "/categories", object{"label": "a", "icon": "\x00"}, http.StatusUnprocessableEntity)
}
