package ledger_test

import (
	"net/http"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

// TestFormatOfAReceipt also compares the types with the ones net/http finds.
func TestFormatOfAReceipt(t *testing.T) {
	for content, want := range map[string]ledger.ReceiptFormat{
		"\xff\xd8\xff\xe0 picture":     ledger.JPEG,
		"\x89PNG\r\n\x1a\n picture":    ledger.PNG,
		"RIFF\x10\x00\x00\x00WEBPVP8 ": ledger.WebP,
		"%PDF-1.7 page":                ledger.PDF,
	} {
		receipt := ledger.Receipt{Content: []byte(content)}
		format, err := receipt.Format()
		require.NoError(t, err)
		require.Equal(t, want, format)
		require.Equal(t, http.DetectContentType(receipt.Content), format.MediaType())
	}
}

func TestReceiptThatIsNotAPictureNorAPDF(t *testing.T) {
	for _, content := range []string{
		"", "text", "<html><script>alert(1)</script>", "<svg onload='x'/>", "GIF89a", "RIFF", "RIFF\x10\x00\x00\x00WAVE", " %PDF-1.7",
	} {
		receipt := ledger.Receipt{Content: []byte(content)}
		_, err := receipt.Format()
		require.Equal(t, []string{"receipt"}, ledger.InvalidFields(err), "%q", content)
	}
}
