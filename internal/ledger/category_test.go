package ledger_test

import (
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestCategoryInput(t *testing.T) {
	normalized, err := ledger.CategoryInput{Label: "  Pets "}.Normalized()
	require.NoError(t, err)
	require.Equal(t, ledger.CategoryInput{Label: "Pets", Icon: "🏷️"}, normalized)

	_, err = ledger.CategoryInput{Label: "moradia"}.Normalized()
	require.ErrorIs(t, err, ledger.ErrDuplicate)

	_, err = ledger.CategoryInput{Icon: strings.Repeat("x", 17)}.Normalized()
	require.ErrorIs(t, err, ledger.ErrInvalid)
	require.ErrorContains(t, err, "label")
	require.ErrorContains(t, err, "icon")
}
