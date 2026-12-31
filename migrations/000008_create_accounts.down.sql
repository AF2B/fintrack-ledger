ALTER TABLE recurring_entries DROP COLUMN account_id;
ALTER TABLE deleted_transactions DROP COLUMN account_id;
ALTER TABLE transactions DROP COLUMN account_id;
DROP TABLE transfers;
DROP TABLE accounts;
