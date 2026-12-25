# fintrack-ledger

The entries of the FinTrack platform: income, expenses and everything derived
from them. Go, PostgreSQL and no state in memory.

## Run

```bash
make migrate   # starts a local PostgreSQL and applies the migrations
make run       # http://127.0.0.1:8081
```

`make` lists every target; `make ci` is what the pipeline runs.

## API

| Path | What it does |
|---|---|
| `/months`, `/transactions` | the entries of a month, with totals, spending by category and daily balance |
| `/categories` | built-in and custom categories |
| `/installment-plans` | purchases in installments: settle, anticipate, remove |
| `/recurring` | entries that repeat, applied once per month |
| `/months/{month}/close`, `/reopen`, `/archives` | closed months, imported files and the comparison between months |
| `/months/{month}/export`, `/archives/export`, `POST /archives` | Excel files |
| `/backup` | everything an owner has; `PUT` replaces it, `?dry_run=true` only checks |

## Rules

- Amounts are cents. The totals of a month never depend on the filter in use.
- Every request carries `X-Owner-ID`, set by the gateway. **Never expose this
  service**: whoever reaches it can act as any owner.
- A closed month never changes until it is reopened.
- An import and a restore are all or nothing.
- `POST /transactions` and `POST /installment-plans` accept an `Idempotency-Key`
  with a UUID: the same request sent again creates nothing. `anticipate` accepts
  `remaining`, the number of installments ahead on the screen, for the same reason.
- An error follows RFC 9457: `code` is stable, `fields` names what is invalid.

## Versions

Tags are `v1`, `v2`, `v3`... The implementation before `v2` was written in OCaml
and lives on [GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-ledger).
