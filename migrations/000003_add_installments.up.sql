ALTER TABLE transactions
    ADD COLUMN plan_id            uuid,
    ADD COLUMN installment_number integer,
    ADD COLUMN installment_count  integer,
    ADD CONSTRAINT installment_is_complete CHECK (
        num_nulls(plan_id, installment_number, installment_count) IN (0, 3)
        AND installment_number BETWEEN 1 AND installment_count
    );

CREATE UNIQUE INDEX transactions_by_plan
    ON transactions (owner_id, plan_id, installment_number) WHERE plan_id IS NOT NULL;
