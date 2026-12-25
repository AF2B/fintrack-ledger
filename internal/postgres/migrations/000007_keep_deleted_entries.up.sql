-- An entry that was just deleted, so that the person can take it back. The next
-- deletion drops the ones that are no longer recent.
CREATE TABLE deleted_transactions (
    owner_id           uuid        NOT NULL,
    id                 uuid        NOT NULL,
    request_id         uuid,
    recurring_id       uuid,
    recurring_month    date,
    plan_id            uuid,
    installment_number integer,
    installment_count  integer,
    description        text        NOT NULL,
    category           text        NOT NULL,
    direction          text        NOT NULL,
    amount_cents       bigint      NOT NULL,
    occurred_on        date        NOT NULL,
    note               text        NOT NULL,
    deleted_at         timestamptz NOT NULL DEFAULT now(),
    PRIMARY KEY (owner_id, id)
);
