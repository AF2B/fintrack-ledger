package ledger_test

import (
	"strings"
	"testing"

	"github.com/google/uuid"
	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/category"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

func TestCategoryInput(t *testing.T) {
	normalized, err := ledger.CategoryInput{Label: "  Violão "}.Normalized()
	require.NoError(t, err)
	require.Equal(t, ledger.CategoryInput{Label: "Violão", Icon: "🏷️"}, normalized)

	_, err = ledger.CategoryInput{Label: "moradia"}.Normalized()
	require.ErrorIs(t, err, ledger.ErrDuplicate)

	_, err = ledger.CategoryInput{Icon: strings.Repeat("x", 17)}.Normalized()
	require.ErrorIs(t, err, ledger.ErrInvalid)
	require.ErrorContains(t, err, "label")
	require.ErrorContains(t, err, "icon")
}

// Someone may have created "Pets" before it became a built-in category.
func TestOlderCustomCategoryReplacesTheBuiltin(t *testing.T) {
	own := ledger.Category{ID: category.Custom(uuid.New()), Label: "pets", Icon: "🐶"}
	backup := ledger.Backup{Categories: []ledger.Category{own}}
	require.NoError(t, backup.Validate())

	inUse := func(categories []ledger.Category) (ids []string) {
		for _, known := range categories {
			if strings.EqualFold(known.Label, own.Label) && !known.Removed {
				ids = append(ids, known.ID.String())
			}
		}
		return ids
	}
	require.Equal(t, []string{own.ID.String()}, inUse(ledger.AllCategories([]ledger.Category{own})))
	own.Removed = true
	require.Equal(t, []string{"pets"}, inUse(ledger.AllCategories([]ledger.Category{own})))
}
