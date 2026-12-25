# fintrack-ledger

The entries of the FinTrack platform: income, expenses and everything derived
from them. Go, PostgreSQL and no state in memory.

## Run

```bash
make migrate   # starts a local PostgreSQL and applies the migrations
make run       # http://127.0.0.1:8081
```

`make` lists every target; `make ci` is what the pipeline runs.

## Rules

- Amounts are cents. The totals of a month never depend on the filter in use.
- Every request carries `X-Owner-ID`, set by the gateway. **Never expose this
  service**: whoever reaches it can act as any owner.
- An error follows RFC 9457: `code` is stable, `fields` names what is invalid.

## Versions

Tags are `v1`, `v2`, `v3`... The implementation before `v2` was written in OCaml
and lives on [GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-ledger).
