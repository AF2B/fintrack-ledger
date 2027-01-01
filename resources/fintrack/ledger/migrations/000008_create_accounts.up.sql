-- Where the money of a person is. A removed account keeps its row, so that old
-- entries still have a name.
CREATE TABLE accounts (
    owner_id      uuid    NOT NULL,
    id            uuid    NOT NULL DEFAULT uuidv7(),
    name          text    NOT NULL CHECK (name <> ''),
    initial_cents bigint  NOT NULL,
    removed       boolean NOT NULL DEFAULT false,
    PRIMARY KEY (owner_id, id)
);

CREATE UNIQUE INDEX accounts_by_name ON accounts (owner_id, lower(name)) WHERE NOT removed;

-- Money that changes place is neither income nor expense.
CREATE TABLE transfers (
    owner_id        uuid   NOT NULL,
    id              uuid   NOT NULL DEFAULT uuidv7(),
    request_id      uuid,
    from_account_id uuid   NOT NULL,
    to_account_id   uuid   NOT NULL,
    amount_cents    bigint NOT NULL CHECK (amount_cents > 0),
    occurred_on     date   NOT NULL,
    note            text   NOT NULL DEFAULT '',
    PRIMARY KEY (owner_id, id),
    CONSTRAINT transfer_changes_place CHECK (from_account_id <> to_account_id)
);

CREATE INDEX transfers_by_day ON transfers (owner_id, occurred_on, id);
CREATE UNIQUE INDEX transfers_by_request ON transfers (owner_id, request_id) WHERE request_id IS NOT NULL;

-- An entry without an account stays as it always was.
ALTER TABLE transactions ADD COLUMN account_id uuid;
ALTER TABLE deleted_transactions ADD COLUMN account_id uuid;
ALTER TABLE recurring_entries ADD COLUMN account_id uuid;

CREATE INDEX transactions_by_account ON transactions (owner_id, account_id) WHERE account_id IS NOT NULL;
