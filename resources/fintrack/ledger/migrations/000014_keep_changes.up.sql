-- What each entry was before an action touched it. Together with the entries of now, it
-- tells how they were at any instant, and undoes any action. Everything that one
-- transaction changes is one action.
CREATE TABLE entry_changes (
    owner_id       uuid        NOT NULL,
    action_id      uuid        NOT NULL,
    transaction_id uuid        NOT NULL,
    sequence       bigint      NOT NULL GENERATED ALWAYS AS IDENTITY,
    -- Not the start of the transaction: that comes before the turn of the owner.
    changed_at     timestamptz NOT NULL DEFAULT statement_timestamp(),
    -- Nothing when the action created the entry.
    before         jsonb,
    PRIMARY KEY (owner_id, action_id, transaction_id)
);

CREATE INDEX entry_changes_by_entry ON entry_changes (owner_id, transaction_id, sequence);
CREATE INDEX entry_changes_by_time ON entry_changes (owner_id, changed_at);

-- From when on the changes of a person are known. Whoever is not here never had an entry
-- without them.
CREATE TABLE entry_journals (
    owner_id    uuid        NOT NULL PRIMARY KEY,
    known_since timestamptz NOT NULL
);

INSERT INTO entry_journals (owner_id, known_since)
SELECT DISTINCT owner_id, now() FROM transactions;

-- The database itself keeps the changes, so that no way of changing an entry forgets it.
-- Closing a month changes no entry, and an imported file is history only: neither is here.
CREATE FUNCTION keep_entry_changes() RETURNS trigger LANGUAGE plpgsql AS $$
DECLARE
    current_action uuid := nullif(current_setting('fintrack.action', true), '')::uuid;
BEGIN
    IF current_setting('fintrack.journal', true) = 'off' THEN
        RETURN NULL;
    END IF;
    IF current_action IS NULL THEN
        current_action := uuidv7();
        PERFORM set_config('fintrack.action', current_action::text, true);
    END IF;

    -- An entry that changes twice in one action only has the first change.
    IF TG_OP = 'INSERT' THEN
        INSERT INTO entry_changes (owner_id, action_id, transaction_id)
        SELECT line.owner_id, current_action, line.id
        FROM new_lines AS line
        LEFT JOIN archives ON archives.owner_id = line.owner_id AND archives.id = line.archive_id
        WHERE line.archive_id IS NULL OR archives.month IS NOT NULL
        ON CONFLICT DO NOTHING;
    ELSIF TG_OP = 'DELETE' THEN
        INSERT INTO entry_changes (owner_id, action_id, transaction_id, before)
        SELECT line.owner_id, current_action, line.id, to_jsonb(line) - 'archive_id'
        FROM old_lines AS line
        LEFT JOIN archives ON archives.owner_id = line.owner_id AND archives.id = line.archive_id
        WHERE line.archive_id IS NULL OR archives.month IS NOT NULL
        ON CONFLICT DO NOTHING;
    ELSE
        INSERT INTO entry_changes (owner_id, action_id, transaction_id, before)
        SELECT line.owner_id, current_action, line.id, to_jsonb(line) - 'archive_id'
        FROM old_lines AS line
        JOIN new_lines AS changed ON changed.owner_id = line.owner_id AND changed.id = line.id
        WHERE (line.description, line.category, line.direction, line.amount_cents, line.occurred_on, line.note,
                line.account_id, line.plan_id, line.installment_number, line.installment_count)
            IS DISTINCT FROM
              (changed.description, changed.category, changed.direction, changed.amount_cents, changed.occurred_on,
                changed.note, changed.account_id, changed.plan_id, changed.installment_number,
                changed.installment_count)
        ON CONFLICT DO NOTHING;
    END IF;
    RETURN NULL;
END;
$$;

CREATE TRIGGER keep_created AFTER INSERT ON transactions
    REFERENCING NEW TABLE AS new_lines
    FOR EACH STATEMENT EXECUTE FUNCTION keep_entry_changes();

CREATE TRIGGER keep_changed AFTER UPDATE ON transactions
    REFERENCING OLD TABLE AS old_lines NEW TABLE AS new_lines
    FOR EACH STATEMENT EXECUTE FUNCTION keep_entry_changes();

CREATE TRIGGER keep_removed AFTER DELETE ON transactions
    REFERENCING OLD TABLE AS old_lines
    FOR EACH STATEMENT EXECUTE FUNCTION keep_entry_changes();
