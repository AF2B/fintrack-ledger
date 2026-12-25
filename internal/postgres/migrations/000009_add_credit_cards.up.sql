-- An account with these days is a credit card. A shorter month uses its last day.
ALTER TABLE accounts
    ADD COLUMN closing_day smallint CHECK (closing_day BETWEEN 1 AND 31),
    ADD COLUMN due_day     smallint CHECK (due_day BETWEEN 1 AND 31),
    ADD CONSTRAINT card_is_complete CHECK (num_nulls(closing_day, due_day) IN (0, 2));
