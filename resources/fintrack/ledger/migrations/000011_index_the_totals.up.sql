-- The totals of a person read every entry since the first one, and the entries of
-- one person are spread over the whole table: one block each. These indexes carry
-- the columns that are added up, so that the totals never read the table.
--
-- They are not built CONCURRENTLY: that waits for the instance that is waiting for
-- its turn to migrate, and neither goes on. Writing waits about one second for each
-- million entries; reading goes on.
CREATE INDEX transactions_totals_by_day
    ON transactions (owner_id, occurred_on, id) INCLUDE (direction, amount_cents, category, archive_id);

CREATE INDEX transactions_totals_by_account
    ON transactions (owner_id, account_id, occurred_on) INCLUDE (direction, amount_cents)
    WHERE account_id IS NOT NULL;

-- An index only replaces the table where VACUUM went after the last write. The
-- usual 20% of changed rows would take months to come.
ALTER TABLE transactions SET (
    autovacuum_vacuum_scale_factor = 0.01,
    autovacuum_vacuum_insert_scale_factor = 0.01
);

-- The new ones start with the same columns.
DROP INDEX transactions_by_day;
DROP INDEX transactions_by_account;
