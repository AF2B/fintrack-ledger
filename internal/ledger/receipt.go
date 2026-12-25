package ledger

import (
	"bytes"
	"errors"

	"github.com/google/uuid"
)

const (
	// MaxReceiptBytes is the largest file that proves an entry.
	MaxReceiptBytes = 2 << 20
	// MaxReceiptsBytes is what the files of an owner add up to. With it, the
	// backup of everything still fits in one request.
	MaxReceiptsBytes = 20 << 20
)

// ErrReceiptsFull reports an owner whose files reached [MaxReceiptsBytes].
var ErrReceiptsFull = errors.New("no room for another receipt")

// ReceiptFormat is the closed set of files that prove an entry. None of them
// runs code in the page that shows it.
type ReceiptFormat uint8

// Every format. The zero value is invalid on purpose.
const (
	JPEG ReceiptFormat = iota + 1
	PNG
	WebP
	PDF
)

// How each format starts. A WebP has its size between the two marks.
const (
	jpegStart  = "\xff\xd8\xff"
	pngStart   = "\x89PNG\r\n\x1a\n"
	riffStart  = "RIFF"
	webpMark   = "WEBP"
	webpMarkAt = 8
	pdfStart   = "%PDF-"
)

// Receipt is the file that proves an entry.
type Receipt struct {
	TransactionID uuid.UUID `json:"transaction_id"`
	Content       []byte    `json:"content"`
}

// Format tells what the file is from what it has: what the client says about it
// is never trusted. The error is a [FieldError] when it is none of the formats.
func (r *Receipt) Format() (ReceiptFormat, error) {
	switch {
	case bytes.HasPrefix(r.Content, []byte(jpegStart)):
		return JPEG, nil
	case bytes.HasPrefix(r.Content, []byte(pngStart)):
		return PNG, nil
	case bytes.HasPrefix(r.Content, []byte(riffStart)) &&
		len(r.Content) > webpMarkAt && bytes.HasPrefix(r.Content[webpMarkAt:], []byte(webpMark)):
		return WebP, nil
	case bytes.HasPrefix(r.Content, []byte(pdfStart)):
		return PDF, nil
	default:
		return 0, &FieldError{Field: "receipt"}
	}
}

// MediaType returns the name of the format in HTTP.
func (f ReceiptFormat) MediaType() string {
	switch f {
	case JPEG:
		return "image/jpeg"
	case PNG:
		return "image/png"
	case WebP:
		return "image/webp"
	case PDF:
		return "application/pdf"
	}
	return "application/octet-stream"
}
