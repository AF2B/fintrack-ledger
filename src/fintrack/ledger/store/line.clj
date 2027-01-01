(ns fintrack.ledger.store.line
  "How an entry becomes a line of the table, and a line becomes an entry."
  (:require
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.direction :as direction]
   [fintrack.ledger.entry :as entry]
   [fintrack.service.database :as database]))

;; Reading

(defn entry-of
  "Returns the entry of a line.
   - line: a row with the columns of an entry"
  [line]
  (let [{:keys [occurred-on account-id]} line]
    (-> (select-keys line [:description :category :amount-cents :note])
        (assoc :direction (direction/parse (:direction line))
               :date occurred-on
               :account account-id)
        entry/present)))

(defn recorded-of
  "Returns the recorded entry of a line.
   - line: a row with the columns that `select` reads"
  [line]
  (let [{:keys [id plan-id installment-number installment-count]} line]
    (cond-> (assoc (entry-of line) :id id)
      plan-id            (assoc :installment {:plan-id plan-id
                                              :number  installment-number
                                              :count   installment-count})
      (:archived line)    (assoc :archived? true)
      (:has-receipt line) (assoc :has-receipt? true)
      (:has-coupon line)  (assoc :has-coupon? true))))

(defn select
  "Returns the entries of an owner.
   - transaction: the transaction
   - owner: who they belong to, which becomes $1
   - condition: what comes after WHERE owner_id = $1, with the order
   - values: the values from $2 on"
  [transaction
   owner
   condition
   &
   values]
  (mapv recorded-of
        (database/rows
         transaction
         ;; Looking for the receipts and the coupons of the owner alone matters:
         ;; with EXISTS, PostgreSQL reads those of every person.
         (into [(str "SELECT id, description, category, direction, amount_cents,
                        occurred_on, note, account_id, plan_id,
                        installment_number::bigint, installment_count::bigint,
                        archive_id IS NOT NULL AS archived,
                        id IN (SELECT transaction_id FROM receipts
                               WHERE owner_id = $1) AS has_receipt,
                        id IN (SELECT transaction_id FROM coupons
                               WHERE owner_id = $1) AS has_coupon
                      FROM transactions
                      WHERE owner_id = $1 "
                     condition)
                owner]
               values))))

(def in-months
  "The condition that leaves out the entries of imported files: they are history
   only."
  "(archive_id IS NULL OR archive_id IN (
     SELECT id FROM archives WHERE owner_id = $1 AND month IS NOT NULL
   ))")

;; Writing

(def ^:private columns
  "What an entry to record has: the name of each column, its type, and how to
   find its value. An entry has only what it needs: the :id of one that existed,
   the :request-id that records it, the :archive-id, the :recurring-id with the
   :recurring-month, and the :installment."
  [["id" "uuid" :id]
   ["request_id" "uuid" :request-id]
   ["archive_id" "uuid" :archive-id]
   ["recurring_id" "uuid" :recurring-id]
   ["recurring_month" "date" :recurring-month]
   ["plan_id" "uuid" (comp :plan-id :installment)]
   ["installment_number" "bigint" (comp :number :installment)]
   ["installment_count" "bigint" (comp :count :installment)]
   ["description" "text" :description]
   ["category" "text" :category]
   ["direction" "text" :direction]
   ["amount_cents" "bigint" :amount-cents]
   ["occurred_on" "date" :date]
   ["note" "text" :note]
   ["account_id" "uuid" :account]])

(def ^:private insert-statement
  (let [names  (map first columns)
        arrays (map-indexed (fn [place [_ column-type]]
                              (str "$" (+ 2 place) "::" column-type "[]"))
                            columns)
        listed (partial str/join ", ")]
    (str "INSERT INTO transactions (owner_id, " (listed names) ")
          SELECT $1, coalesce(id, uuidv7()), " (listed (rest names)) "
          FROM unnest(" (listed arrays) ") AS line (" (listed names) ")")))

(defn- insertion
  [statement
   owner
   entries]
  (into [statement owner]
        (map (fn [[_ _ value-of]] (mapv value-of entries)))
        columns))

(defn insert!
  "Records entries, in order, in a single statement.
   - transaction: the transaction
   - owner: who they belong to
   - entries: the entries, with their links"
  [transaction
   owner
   entries]
  (database/execute! transaction (insertion insert-statement owner entries)))

(defn insert-one!
  "Records one entry and returns its identifier.
   - transaction: the transaction
   - owner: who it belongs to
   - one: the entry, with its links"
  [transaction
   owner
   one]
  (database/value transaction
                  (insertion (str insert-statement " RETURNING id")
                             owner
                             [one])))

(def values-of
  "Returns the values of an entry, in the order of the columns: description,
   category, direction, amount_cents, occurred_on, note and account_id."
  (juxt :description :category :direction :amount-cents :date :note :account))

(def open-columns
  "Every column of an open entry: none may be lost on the way back."
  (str "owner_id, id, request_id, recurring_id, recurring_month, plan_id, "
       "installment_number, installment_count, description, category, "
       "direction, amount_cents, occurred_on, note, account_id"))

(defn days-of
  "Returns the first and the last day of a sequence of months, for BETWEEN.
   - start: the first month
   - end: the last one"
  [start end]
  [(calendar/first-day start) (calendar/last-day end)])
