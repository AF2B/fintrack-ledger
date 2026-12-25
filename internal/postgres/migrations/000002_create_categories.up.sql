-- A removed category keeps its row, so that old entries still have a name.
CREATE TABLE categories (
    owner_id uuid    NOT NULL,
    id       uuid    NOT NULL DEFAULT uuidv7(),
    label    text    NOT NULL CHECK (label <> ''),
    icon     text    NOT NULL,
    removed  boolean NOT NULL DEFAULT false,
    PRIMARY KEY (owner_id, id)
);

CREATE UNIQUE INDEX categories_by_label ON categories (owner_id, lower(label)) WHERE NOT removed;
