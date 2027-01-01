-- A person may apply a recurring entry to a later month first. The last month alone
-- says nothing about the ones in between.
ALTER TABLE recurring_entries
    ADD COLUMN applied_months date[] NOT NULL DEFAULT '{}',
    -- Set when a recorded entry is repeated from its month on.
    ADD COLUMN first_month    date;

UPDATE recurring_entries AS recurring
SET applied_months = ARRAY(
    SELECT recurring.last_month
    UNION
    SELECT recurring_month FROM transactions
    WHERE owner_id = recurring.owner_id AND recurring_id = recurring.id
    UNION
    SELECT recurring_month FROM deleted_transactions
    WHERE owner_id = recurring.owner_id AND recurring_id = recurring.id
    ORDER BY 1
)
WHERE last_month IS NOT NULL;
