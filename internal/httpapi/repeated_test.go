package httpapi_test

import (
	"net/http"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"
)

// A person sends again what got no answer, although it was recorded.
func TestRepeatedRequestCreatesOnce(t *testing.T) {
	purchase := entry("Notebook", "outro", "saida", 10000, today)
	purchase["installments"] = 3
	for path, body := range map[string]object{
		"/transactions":      entry("Mercado", "outro", "saida", 10000, today),
		"/installment-plans": purchase,
	} {
		t.Run(path, func(t *testing.T) {
			person := newPerson(t)
			key := uuid.NewString()

			first := person.callOnce(http.MethodPost, path, key, body, http.StatusCreated)
			again := person.callOnce(http.MethodPost, path, key, body, http.StatusCreated)
			require.Equal(t, string(first), string(again))
			require.Equal(t, 1, person.month("2026-04").Count)

			body["description"] = "Outra coisa"
			refused := read[struct{ Code string }](t,
				person.callOnce(http.MethodPost, path, key, body, http.StatusConflict))
			require.Equal(t, "already_sent", refused.Code)
			person.callOnce(http.MethodPost, path, uuid.NewString(), body, http.StatusCreated)
			person.another().callOnce(http.MethodPost, path, key, body, http.StatusCreated)
			person.callOnce(http.MethodPost, path, "x", body, http.StatusBadRequest)
			require.Equal(t, 2, person.month("2026-04").Count)
		})
	}
}

// A person anticipates one installment, gets no answer, and tries again.
func TestRepeatedAnticipationMovesOneInstallment(t *testing.T) {
	person := newPerson(t)
	purchase := entry("Notebook", "outro", "saida", 30000, today)
	purchase["installments"] = 3
	key := uuid.NewString()
	person.callOnce(http.MethodPost, "/installment-plans", key, purchase, http.StatusCreated)
	path := "/installment-plans/" + key + "/anticipate"

	person.call(http.MethodPost, path+"?remaining=2", nil, http.StatusNoContent)
	refused := read[struct{ Code string }](t,
		person.call(http.MethodPost, path+"?remaining=2", nil, http.StatusConflict))
	require.Equal(t, "plan_changed", refused.Code)
	require.Equal(t, 2, person.month("2026-04").Count)

	person.call(http.MethodPost, path+"?remaining=x", nil, http.StatusBadRequest)
	person.call(http.MethodPost, path, nil, http.StatusNoContent)
	require.Equal(t, 3, person.month("2026-04").Count)
}

// The answer of a repeated request does not depend on what happened later.
func TestRepeatedRequestAfterTheMonthIsClosed(t *testing.T) {
	person := newPerson(t)
	key := uuid.NewString()
	body := entry("Mercado", "outro", "saida", 10000, today)
	person.callOnce(http.MethodPost, "/transactions", key, body, http.StatusCreated)
	person.call(http.MethodPost, "/months/2026-04/close", nil, http.StatusNoContent)

	person.callOnce(http.MethodPost, "/transactions", key, body, http.StatusCreated)
	require.Equal(t, 1, person.month("2026-04").Count)
}
