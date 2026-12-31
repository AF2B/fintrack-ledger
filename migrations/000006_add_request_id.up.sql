-- The key that the client gave to the request that created the entry: sending it
-- again creates nothing.
ALTER TABLE transactions ADD COLUMN request_id uuid;

CREATE UNIQUE INDEX transactions_by_request
    ON transactions (owner_id, request_id) WHERE request_id IS NOT NULL;
