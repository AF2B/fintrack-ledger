# fintrack-ledger

The entries of the FinTrack platform: income, expenses and everything derived
from them. Clojure, over the [Borba framework](https://github.com/AF2B/be-boilerplate),
PostgreSQL and no state in memory.

[![Quality](https://github.com/AF2B/fintrack-ledger/actions/workflows/quality.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-ledger/actions/workflows/quality.yml)
[![Tests](https://github.com/AF2B/fintrack-ledger/actions/workflows/test.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-ledger/actions/workflows/test.yml)
[![Documentation](https://github.com/AF2B/fintrack-ledger/actions/workflows/docs.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-ledger/actions/workflows/docs.yml)
[![Security](https://github.com/AF2B/fintrack-ledger/actions/workflows/security.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-ledger/actions/workflows/security.yml)
[![Version](https://img.shields.io/github/v/tag/AF2B/fintrack-ledger?label=version)](https://github.com/AF2B/fintrack-ledger/tags)

- [Run](#run)
- [Architecture](#architecture)
- [API](#api)
- [Rules](#rules)
- [Development](#development)
- [Versions](#versions)

## Run

```bash
make run   # starts a local PostgreSQL, creates the tables and answers on http://127.0.0.1:8081
```

`make` lists every target.

| Setting | What it is | Default |
|---|---|---|
| `DATABASE_URL` | the PostgreSQL of this service | required |
| `LISTEN_ADDRESS` | where it answers | `:8081` |
| `ADMIN_ADDRESS` | where the metrics are | `127.0.0.1:9091` |
| `TIME_ZONE` | the zone that says which day is today | `America/Sao_Paulo` |
| `LOG_LEVEL` | `debug`, `info`, `warning` or `error` | `info` |

## Architecture

An arrow means "imports". The rules are in the middle, are pure, and know nothing about
HTTP, spreadsheets or the database. `api` and `store` have one namespace for each subject.
The routes, the settings and the steps of the tables are data, in `config.edn`.

```mermaid
flowchart TD
  main["program<br/>command line"] --> config["config.edn<br/>routes and settings"]
  config --> api["api<br/>requests and answers"]
  api --> store["store<br/>tables and transactions"]
  api --> spreadsheet["spreadsheet<br/>files"]
  api --> rules
  store --> rules
  spreadsheet --> rules
  subgraph rules [Rules]
    direction LR
    month["month, archive, change<br/>summary, tag"]
    plan["plan, recurring<br/>card, account"]
    past["journal"]
    ahead["forecast, allowance<br/>scenario, simulation"]
    file["review, suggestion<br/>coupon, price, inflation, shopping, backup"]
  end
  rules --> domain["fintrack-domain<br/>money, dates and tables"]
```

Every write of a person waits for the previous one of the same person. This is what
happens to a new entry:

```mermaid
flowchart TD
  request([New entry]) --> valid{{"Are the values valid?"}}
  valid -->|no| invalid(["422 with the fields"])
  valid -->|yes| lock[Transaction, one per person at a time]
  lock --> sent{{"Was this Idempotency-Key<br/>already used?"}}
  sent -->|"yes, same content"| same([The entry that already exists])
  sent -->|"yes, other content"| already(["409 already_sent"])
  sent -->|no| closed{{"Is the month closed?"}}
  closed -->|yes| conflict(["409 month_closed"])
  closed -->|no| write([Entry recorded])
```

The life of a month:

```mermaid
flowchart LR
  open(["Open<br/>add, change and remove"]) -->|"close, when it has entries"| closed(["Closed<br/>only read and export"])
  closed -->|reopen| open
```

The database keeps what each entry was before an action touched it, whoever changed it. The
entries of now and these changes tell how everything was at any instant:

```mermaid
flowchart TD
  ask(["How was the month on that day?"]) --> after["First change of each entry after that day"]
  after --> known{{"Did the entry change?"}}
  known -->|no| now[As it is now]
  known -->|"yes, and it existed"| was[As it was before that change]
  known -->|"yes, and it was created"| absent[It was not there]
```

Undoing an action puts its entries back as they were, and is one more action:

```mermaid
flowchart TD
  undo([Undo an action]) --> later{{"Did a later action<br/>touch the same entries?"}}
  later -->|yes| changed(["409 changed_since"])
  later -->|no| closed{{"Is one of the months closed?"}}
  closed -->|yes| conflict(["409 month_closed"])
  closed -->|no| back([Entries as they were])
```

How the import reads a spreadsheet, whoever made it (`.xlsx`, `.xls`, `.csv` and the
others that `fintrack.table`, of `fintrack-domain`, opens):

```mermaid
flowchart TD
  file([Spreadsheet]) --> header{{"Is there a sheet with a date<br/>and an amount in the header?"}}
  header -->|no| refused(["422 with what is wrong"])
  header -->|yes| direction{{"What tells income<br/>from expense?"}}
  direction -->|"a column with the word"| lines
  direction -->|"one column for each"| lines
  direction -->|"the minus sign"| lines
  direction -->|"nothing: it is a list of expenses"| lines
  lines["Each line, without sums and balances"] --> category{{"Is the category known?"}}
  category -->|yes| entry
  category -->|"no category: suggested by the description"| entry
  category -->|"no: Outro, with the name in the note"| entry
  entry{{"Is every line valid?"}}
  entry -->|no| refused
  entry -->|yes| target{{"Where to?"}}
  target -->|"POST /archives"| recorded([Archive recorded])
  target -->|"POST /transactions/review"| compared["Compared with the entries of these months"]
  compared --> chosen(["The person chooses, and sends them to /transactions/batch"])
```

A column with the name of an account, such as "Conta", puts each line in the account
with that name. The name of an account that the person does not have stays in the note,
and the entry has none. A number, which banks write there, is left out.

A line repeats an entry when the day, the direction and the amount are the same:
the bank and the person rarely use the same words. Each entry is repeated only
once by a file, since two coffees of the same price are two entries.

A category is suggested by what the person did with the same description before,
and then by usual words, such as "farmácia". A wrong one is worse than none: what
leaves doubt goes to Outro.

## API

| Path | What it does |
|---|---|
| `/months`, `/transactions` | the entries of a month, with totals, spending by category, totals of each tag and daily balance. A tag is a `#word` in the note |
| `GET /transactions/search` | the entries of every month that match a filter, the newest 200, with the totals of all of them. It takes the filter of `/transactions`, where `account=none` lists what is in no account |
| `POST /transactions/category`, `/delete`, `/restore` | changes the category of several entries, deletes them or takes them back: all or none |
| `GET /months/{month}/changes` | expenses of a month against the month before, by category, the largest change first. In the month that is still going on, both count until the day of today |
| `GET /months/forecast` | balance of the next 6 months, from what the accounts started with, what is recorded and what repeats every month |
| `POST /months/simulation` | compares the next months, up to 24, with a scenario: `purchases`, `monthly` income or expenses, `recurring` changes and `settlements` of plans. It tells the first month below zero and the card statements that grow. `living_cents` is what a month spends besides installments and recurring entries: the average of the last 3 months when missing. A change that no longer applies is refused with its place, such as `recurring[0]`. It records nothing |
| `GET /transactions/upcoming` | expenses of the next 7 days, recorded or not, and the statements of credit cards still to be paid, overdue ones included. A debt from before the card was registered has no due day and stays out. What goes to a card is only in its statement |
| `GET /transactions/allowance` | how much can be spent today without any day until the next large income, or in the next 31 days, going below zero. It takes the bills, the card statements on their due day and `reserved_cents`, what the person wants to put aside. The answer has every movement, the tightest day, the income it waits for and the `late` income, which does not count until it is recorded |
| `GET /transactions/journal` | what the person did to the entries in the last year, 30 actions at a time, the newest first: how many entries each one created, changed and removed, and five of them before and after. `next` is the `before` of the next page |
| `GET /transactions/journal/month` | a `month` as it was at the end of the day `on`, its totals now or at the end of the day `until`, and every entry that changed between them. A day before `known_since` is refused |
| `POST /transactions/journal/{id}/undo` | undoes an action, unless a later one touched the same entries |
| `POST /transactions/{id}/restore` | takes back an entry deleted in the last 10 minutes |
| `/transactions/{id}/receipt` | the picture or the PDF that proves an entry, up to 2 MB each and 20 MB per person |
| `/transactions/{id}/coupon` | what was bought with an entry, item by item. A coupon belongs to a single entry: `409` when another one has it |
| `GET /transactions/coupon-matches` | the entry that already has the coupon of a `key`, and the expenses it may be: the same `total_cents`, up to 3 days from the `date` |
| `GET /transactions/prices` | prices of the last 12 months: first, latest and cheapest store of each product, and what the same basket cost before and costs now |
| `POST /transactions/shopping` | where a list (`{"items": [{"description", "unit", "quantity_e4"}], "trip_cost_cents"}`) costs less, in one store or divided between two, by the latest price that the person paid in each one. Each item has the day of its price. It records nothing |
| `POST /transactions/inflation` | how much more the products bought again after 28 days or more cost now, beside the official index that the body brings (`{"index": [{"month", "change_bp"}]}`), and which ones weigh the most. Below 5 products there is no answer, only their count. It records nothing |
| `/accounts`, `POST /transactions/account` | where the money is, with what each account has today; moves several entries to one |
| `GET /accounts/{id}/statements` | statements of a credit card: two closed, with what is left to pay and what is already scheduled, plus what is owed from before them and the total to pay, the open one and the next three |
| `GET /accounts/{id}/statements/{day}` | what is in the statement that closes on that day, the newest 200, with the totals of all of it |
| `/transfers` | money that moves between two accounts: neither income nor expense. `GET` lists the latest 100, and `PUT` corrects one |
| `/categories` | built-in and custom categories |
| `GET /categories/suggestion` | category and direction that an entry with a `description` probably has: what the owner did before wins over what a word usually means. Both are `null` without a guess |
| `/installment-plans` | purchases in installments: settle, anticipate, remove |
| `/recurring` | entries that repeat, applied once per month, in any order: the forecast expects one in every month that did not receive it. A `POST` with the `source` of a recorded entry repeats it from its month on, without a second one there. The same entry may repeat in two accounts, as the fee of two banks |
| `GET /recurring/summary` | income and expenses that every month has at least: the sum of the recurring entries |
| `/months/{month}/close`, `/reopen`, `/archives` | closed months, imported files and the comparison between months and years |
| `/months/{month}/export`, `/archives/export` | Excel files with the entries |
| `GET /archives/transactions` | every entry of the history, for the report |
| `POST /archives` | imports spreadsheets and OFX statements into the history |
| `POST /transactions/review` | reads the same spreadsheets and records nothing: tells what is repeated (a purchase with a coupon, up to 3 days away), what is in a closed month and which accounts the owner does not have |
| `POST /transactions/batch` | records up to 5,000 entries, all or none |
| `/backup` | everything an owner has; `PUT` replaces it, `?dry_run=true` only checks |

## Rules

- Amounts are cents. The totals of a month never depend on the filter in use.
- Every request carries `X-Owner-ID`, set by the gateway. **Never expose this
  service**: whoever reaches it can act as any owner.
- A closed month never changes until it is reopened.
- An account is optional. Its balance is the initial amount, plus its entries and
  transfers until today.
- A receipt is a JPEG, a PNG, a WebP or a PDF, told by its content and never by what
  the client says. It follows its entry: a deleted one comes back with it, and one
  gone for good takes it along. The limits keep the backup within one request.
- An account with a closing and a due day is a credit card. A purchase on the closing
  day goes to the next statement. Paying a statement is a transfer to the card.
- What can be spent is the least money of the next days, less what is put aside. The wait ends
  at the largest income of these days: a small one on the way counts, but hides no bill.
- An import and a restore are all or nothing.
- The journal knows the entries, for one year. Closing a month changes none of them, and an
  imported file is not in it. An entry that comes back more than 10 minutes after it was deleted
  has no receipt and no coupon. Erasing everything erases the journal too, and a backup has none.
- `POST /transactions`, `/transactions/batch`, `/installment-plans` and `/transfers` accept an
  `Idempotency-Key` with a UUID: the same request sent again creates nothing. `anticipate` accepts
  `remaining`, the number of installments ahead on the screen, for the same reason.
- An error follows RFC 9457: `code` is stable, `fields` names what is invalid.

## Development

It needs Java 25, the [Clojure CLI](https://clojure.org/guides/install_clojure),
[babashka](https://babashka.org) and Docker.

Run `make` to list the targets. `make ci` runs what the pipelines run.

| Pipeline | What it does |
|---|---|
| [Quality](.github/workflows/quality.yml) | format, lint, conventions and no reflection |
| [Tests](.github/workflows/test.yml) | every test, with a real PostgreSQL |
| [Documentation](.github/workflows/docs.yml) | links |
| [Security](.github/workflows/security.yml) | secrets in the history and known vulnerabilities |

They are written once, in [`fintrack`](https://github.com/AF2B/fintrack/tree/main/.github/workflows).
The same repository builds the image and the final program, which has every service inside.

## Versions

Tags are `v1`, `v2`, `v3`... The [changelog](CHANGELOG.md) says what each one
brought. The implementation before `v2` was written in OCaml and lives on
[GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-ledger); the one from `v2` to `v67`
was written in Go, and the one from `v68` to `v73` in Haskell.
