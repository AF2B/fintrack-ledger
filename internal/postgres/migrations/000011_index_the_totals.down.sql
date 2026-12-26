CREATE INDEX transactions_by_day ON transactions (owner_id, occurred_on, id);
CREATE INDEX transactions_by_account ON transactions (owner_id, account_id) WHERE account_id IS NOT NULL;

ALTER TABLE transactions RESET (autovacuum_vacuum_scale_factor, autovacuum_vacuum_insert_scale_factor);

DROP INDEX transactions_totals_by_day;
DROP INDEX transactions_totals_by_account;
