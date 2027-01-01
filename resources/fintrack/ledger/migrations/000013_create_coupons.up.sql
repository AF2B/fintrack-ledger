-- The fiscal coupon of an entry. As a receipt, it has no link to the entry because a
-- deleted one can still come back: each write drops the coupons that nothing refers to.
CREATE TABLE coupons (
    owner_id       uuid   NOT NULL,
    transaction_id uuid   NOT NULL,
    access_key     text   NOT NULL,
    store          text   NOT NULL,
    bought_on      date   NOT NULL,
    total_cents    bigint NOT NULL CHECK (total_cents > 0),
    PRIMARY KEY (owner_id, transaction_id),
    UNIQUE (owner_id, access_key)
);

CREATE TABLE coupon_items (
    owner_id         uuid    NOT NULL,
    transaction_id   uuid    NOT NULL,
    position         integer NOT NULL,
    description      text    NOT NULL,
    code             text    NOT NULL,
    quantity_e4      bigint  NOT NULL CHECK (quantity_e4 > 0),
    unit             text    NOT NULL,
    unit_price_cents bigint  NOT NULL CHECK (unit_price_cents >= 0),
    total_cents      bigint  NOT NULL CHECK (total_cents >= 0),
    PRIMARY KEY (owner_id, transaction_id, position),
    FOREIGN KEY (owner_id, transaction_id) REFERENCES coupons ON DELETE CASCADE
);
