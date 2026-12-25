-- The file that proves an entry. It has no link to the entry because a deleted
-- one can still come back: each write drops the files that nothing refers to.
CREATE TABLE receipts (
    owner_id       uuid  NOT NULL,
    transaction_id uuid  NOT NULL,
    content        bytea NOT NULL CHECK (octet_length(content) > 0),
    PRIMARY KEY (owner_id, transaction_id)
);

-- Pictures and PDFs are already compressed.
ALTER TABLE receipts ALTER COLUMN content SET STORAGE EXTERNAL;
