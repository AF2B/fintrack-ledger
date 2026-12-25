-- Every key starts with the owner: no query can reach the data of someone else.
CREATE TABLE transactions (
    owner_id     uuid   NOT NULL,
    id           uuid   NOT NULL DEFAULT uuidv7(),
    description  text   NOT NULL CHECK (description <> ''),
    category     text   NOT NULL,
    direction    text   NOT NULL CHECK (direction IN ('entrada', 'saida')),
    amount_cents bigint NOT NULL CHECK (amount_cents > 0),
    occurred_on  date   NOT NULL,
    note         text   NOT NULL DEFAULT '',
    PRIMARY KEY (owner_id, id)
);

CREATE INDEX transactions_by_day ON transactions (owner_id, occurred_on, id);
