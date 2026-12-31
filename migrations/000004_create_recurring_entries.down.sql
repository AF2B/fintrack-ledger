ALTER TABLE transactions
    DROP COLUMN recurring_id,
    DROP COLUMN recurring_month;

DROP TABLE recurring_entries;
