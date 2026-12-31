-- An archive is a closed month or an imported file. Its entries never change.
CREATE TABLE archives (
    owner_id      uuid NOT NULL,
    id            uuid NOT NULL DEFAULT uuidv7(),
    name          text NOT NULL CHECK (name <> ''),
    origin        text NOT NULL CHECK (origin IN ('fechamento', 'importacao')),
    month         date,
    registered_on date NOT NULL,
    PRIMARY KEY (owner_id, id),
    UNIQUE (owner_id, name),
    UNIQUE (owner_id, month),
    CHECK ((origin = 'fechamento') = (month IS NOT NULL))
);

ALTER TABLE transactions
    ADD COLUMN archive_id uuid,
    ADD CONSTRAINT transactions_archive FOREIGN KEY (owner_id, archive_id) REFERENCES archives (owner_id, id);

CREATE INDEX transactions_by_archive ON transactions (owner_id, archive_id) WHERE archive_id IS NOT NULL;
