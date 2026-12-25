CREATE TABLE recurring_entries (
    owner_id     uuid     NOT NULL,
    id           uuid     NOT NULL DEFAULT uuidv7(),
    description  text     NOT NULL CHECK (description <> ''),
    category     text     NOT NULL,
    direction    text     NOT NULL CHECK (direction IN ('entrada', 'saida')),
    amount_cents bigint   NOT NULL CHECK (amount_cents > 0),
    day          smallint NOT NULL CHECK (day BETWEEN 1 AND 31),
    note         text     NOT NULL DEFAULT '',
    last_month   date,
    PRIMARY KEY (owner_id, id)
);

ALTER TABLE transactions
    ADD COLUMN recurring_id    uuid,
    ADD COLUMN recurring_month date,
    ADD CONSTRAINT recurring_is_complete CHECK (num_nulls(recurring_id, recurring_month) IN (0, 2));

-- The same recurring entry never lands twice in a month.
CREATE UNIQUE INDEX transactions_by_recurring
    ON transactions (owner_id, recurring_id, recurring_month) WHERE recurring_id IS NOT NULL;
