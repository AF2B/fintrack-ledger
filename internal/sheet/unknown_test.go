package sheet_test

import (
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
	"github.com/AF2B/fintrack-ledger/internal/sheet"
)

func TestUnknownAccountIsReadBackFromTheNote(t *testing.T) {
	tests := []struct {
		name string
		note string
		want *ledger.UnknownAccount
	}{
		{"alone", "Conta no arquivo: Nubank", &ledger.UnknownAccount{Name: "Nubank"}},
		{"after a note", "obs · Conta no arquivo: Nubank", &ledger.UnknownAccount{Name: "Nubank", Note: "obs"}},
		{
			"after a category", "obs · Categoria no arquivo: Casa · Conta no arquivo: A · B",
			&ledger.UnknownAccount{Name: "A · B", Note: "obs · Categoria no arquivo: Casa"},
		},
		{"none", "obs", nil},
		{"empty", "", nil},
		{"without a name", "Conta no arquivo: ", nil},
		{"in a sentence", "vi a Conta no arquivo: sumiu", nil},
		{"too long for an account", "Conta no arquivo: " + strings.Repeat("x", 41), nil},
	}
	for _, test := range tests {
		t.Run(test.name, func(t *testing.T) {
			require.Equal(t, test.want, sheet.UnknownAccount(test.note))
		})
	}
}
