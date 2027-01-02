# Changelog

What each version brought. The newest one comes first.

## v75 (2027-01-02)

- A category that a person created and a product of the inflation tell the same fields as before v74, without two that the site never used

## v74 (2027-01-01)

- The service is written in Clojure, over the Borba framework, with the same routes, the same formats of file and the same tables: it opens the database that v73 left
- A route, a setting and a step of the tables are data, in one file

## v73 (2027-01-01)

- `GET /transactions/journal` lists everything that a person did to the entries of the last year, and `POST /transactions/journal/{id}/undo` undoes any of it
- `GET /transactions/journal/month` tells how a month was at the end of any day, and what changed since then or until another day
- Erasing the entries or the history, and restoring a backup, erases this memory too

## v72 (2027-01-01)

- `POST /transactions/shopping` tells in which store a shopping list costs less, or how to divide it between two, with the cost of each trip

## v71 (2027-01-01)

- `POST /transactions/inflation` tells how much more a person pays for what they buy again, beside the official index, and which products weigh the most

## v70 (2027-01-01)

- `GET /transactions/allowance` tells how much a person can spend today without any day until the next large income going below zero, with every movement behind the number

## v69 (2026-12-31)

- A file above the limit is always answered with its reason: before, the connection could break and the person saw a network error
- A restart of the database is not noticed by who uses the application: before, the first requests after it failed
- A program that cannot start tells the reason in one line, such as the setting that is missing

## v68 (2026-12-31)

- The service is written in Haskell, with the same routes, the same formats of file and the same tables: it opens the database that v67 left
- Settings only come from the environment: the YAML file of `--config` is gone
- Four pipelines check the format, the tests, the documentation and the security

## v67 (2026-12-26)

- Total that settles a statement

## v66 (2026-12-26)

- Statement recognizes a purchase with a coupon

## v65 (2026-12-26)

- Installments of closed months are not to pay

## v64 (2026-12-26)

- Simulator counts a settled sale as income

## v63 (2026-12-26)

- Coupon of a deleted entry is hidden

## v62 (2026-12-26)

- Recurring entries start in the month the person chose

## v61 (2026-12-26)

- Simulator tells which change no longer applies

## v60 (2026-12-26)

- Coupons of the entries and comparison of prices

## v59 (2026-12-26)

- Scenarios compared with the next months

## v58 (2026-12-26)

- The forecast starts with the money of the accounts

## v57 (2026-12-26)

- The forecast expects the months skipped by applying ahead

## v56 (2026-12-26)

- Files are recognized after an account is created again

## v55 (2026-12-26)

- Long lines also offer to create their account

## v54 (2026-12-26)

- Only an entry of the month can repeat

## v53 (2026-12-26)

- Equal recurring entries live in different accounts

## v52 (2026-12-26)

- Settling a plan never goes above the limit of an entry

## v51 (2026-12-26)

- Add up the recurring entries of a month

## v50 (2026-12-26)

- Correct a recorded transfer

## v49 (2026-12-26)

- Suggest the category of a description

## v48 (2026-12-26)

- Compare the expenses with the month before

## v47 (2026-12-26)

- Count the descriptions of a store together

## v46 (2026-12-26)

- Keep equal entries of different accounts

## v45 (2026-12-26)

- Tell which accounts of a file the owner does not have

## v44 (2026-12-26)

- List what is in a statement of a credit card

## v43 (2026-12-26)

- Repeat a recorded entry from its month on

## v42 (2026-12-26)

- List the entries that are in no account

## v41 (2026-12-26)

- Search the entries of every month

## v40 (2026-12-26)

- Find an entry by its note as well

## v39 (2026-12-26)

- Read the account of each entry from the imported file

## v38 (2026-12-26)

- Fix the import of statements, the forecast, the installments and the restore of backups

## v37 (2026-12-26)

- Months and history are read with less memory

## v36 (2026-12-26)

- One person no longer holds every connection

## v35 (2026-12-26)

- Totals of a person are read from the index

## v34 (2026-12-25)

- More OFX statements are read

## v33 (2026-12-25)

- A statement that only has income is read as income

## v32 (2026-12-25)

- Statements of more banks and cards are read

## v31 (2026-12-25)

- Statements with lines of zero are imported

## v30 (2026-12-25)

- The opening debt of a card is not overdue

## v29 (2026-12-25)

- Older debt of a card is no longer hidden

## v28 (2026-12-25)

- Scheduled payments count in the statements

## v27 (2026-12-25)

- Overdue statements stay until they are paid

## v26 (2026-12-25)

- The account wherever an entry is read

## v25 (2026-12-25)

- Statements that are about to be due

## v24 (2026-12-25)

- Receipts of the entries

## v23 (2026-12-25)

- What is left to pay of a statement

## v22 (2026-12-25)

- Statements of a credit card

## v21 (2026-12-25)

- Count a recurring entry once in the forecast when the accounts differ

## v20 (2026-12-25)

- Keep money in separate accounts

## v19 (2026-12-25)

- Total the entries of a month by tag

## v18 (2026-12-25)

- Change, delete or take back several entries at once

## v17 (2026-12-25)

- Compare the years of the history

## v16 (2026-12-25)

- Forecast the balance and list the expenses of the next days

## v15 (2026-12-25)

- Take back a deleted entry and import OFX and .ods files

## v14 (2026-12-25)

- Review a bank statement before recording it in the open months

## v13 (2026-12-25)

- Import spreadsheets of any bank or person

## v12 (2026-12-25)

- Find an entry whatever its accents

## v11 (2026-12-25)

- The next month can be planned, and one installment is anticipated at a time

## v10 (2026-12-25)

- Entries sent twice are created once, and income is not a debt

## v9 (2026-12-25)

- Recurring entries, Excel dates and installments without surprises

## v8 (2026-12-25)

- Save and restore everything an owner has

## v7 (2026-12-25)

- Export and import entries as Excel files

## v6 (2026-12-25)

- Close and reopen months, and compare them in the history

## v5 (2026-12-25)

- Repeat entries every month without duplicates

## v4 (2026-12-25)

- Split a purchase into installments, settle and anticipate them

## v3 (2026-12-25)

- Create and remove custom categories

## v2 (2026-12-25)

- Record, change, list and remove transactions, with the totals of each month

## v1 (2026-09-27)

- The implementation in OCaml, which lives on GitLab
