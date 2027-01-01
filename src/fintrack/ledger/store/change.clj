(ns fintrack.ledger.store.change
  "How the data of an owner changes, and what a change checks before it writes.
   Each check returns nil, or the failure that refuses the change."
  (:require
   [borba.railway :as railway]
   [fintrack.category :as category]
   [fintrack.ledger.check :as check]
   [fintrack.service.database :as database]))

(defn- drop-loose!
  "Drops the receipts and the coupons that no entry refers to. A deleted entry
   still does, because it can come back."
  [transaction owner]
  (doseq [table ["receipts" "coupons"]]
    (database/execute!
     transaction
     [(str "DELETE FROM " table " AS file
            WHERE owner_id = $1
              AND NOT EXISTS (SELECT FROM transactions
                WHERE owner_id = file.owner_id AND id = file.transaction_id)
              AND NOT EXISTS (SELECT FROM deleted_transactions
                WHERE owner_id = file.owner_id AND id = file.transaction_id)")
      owner])))

(defn- drop-old!
  "Drops what nobody can come back to."
  [transaction owner]
  (database/execute! transaction
                     ["DELETE FROM entry_changes
                       WHERE owner_id = $1
                         AND changed_at < now() - interval '1 year'"
                      owner])
  (drop-loose! transaction owner))

(defn- tidy
  [owner action]
  (fn [transaction]
    (let [result (action transaction)]
      (when-not (railway/left? result)
        (drop-old! transaction owner))
      result)))

(defn change!
  "Changes the data of an owner, one change at a time, and returns what the
   action returned. Whatever removed an entry for good, its receipt and its
   coupon go along.
   - database: the database
   - owner: who the data belongs to
   - action: a function of the transaction"
  [database
   owner
   action]
  (database/change! database owner (tidy owner action)))

(defn try-change
  "Finds out whether a change is possible, as `change!` would do it, and changes
   nothing.
   - database: the database
   - owner: who the data belongs to
   - action: a function of the transaction"
  [database
   owner
   action]
  (database/try-change database owner (tidy owner action)))

(defn forget-changes!
  "Forgets every change of the entries, and keeps none until the end of this
   one. Whoever erases everything, or brings a backup, leaves nothing behind.
   - transaction: the transaction
   - owner: who the changes belong to"
  [transaction owner]
  (database/script! transaction "SET LOCAL fintrack.journal = 'off'")
  (database/execute! transaction
                     ["DELETE FROM entry_changes WHERE owner_id = $1" owner])
  (database/execute! transaction
                     ["INSERT INTO entry_journals (owner_id, known_since)
                       VALUES ($1, now())
                       ON CONFLICT (owner_id)
                       DO UPDATE SET known_since = excluded.known_since"
                      owner]))

(defn change-one!
  "Runs a statement about one line, which must be there.
   - transaction: the transaction
   - statement: the statement with its values"
  [transaction statement]
  (when (zero? (database/execute! transaction statement))
    (railway/failure :not-found)))

;; What refuses a change

(defn check-category
  "Refuses a custom category that the owner never had.
   - transaction: the transaction
   - owner: who the category belongs to
   - code: the code of the category"
  [transaction
   owner
   code]
  (when-let [id (category/custom-id code)]
    (when-not (database/value transaction
                              ["SELECT EXISTS (SELECT 1 FROM categories
                                               WHERE owner_id = $1 AND id = $2)"
                               owner
                               id])
      (check/invalid ["category"]))))

(defn check-accounts
  "Refuses an account that the owner never had. No account is always accepted.
   - transaction: the transaction
   - owner: who the accounts belong to
   - accounts: identifiers, or nil"
  [transaction
   owner
   accounts]
  (let [wanted (into [] (comp (remove nil?) (distinct)) accounts)]
    (when (and (seq wanted)
               (not= (count wanted)
                     (database/value transaction
                                     ["SELECT count(*) FROM accounts
                                       WHERE owner_id = $1 AND id = ANY($2)"
                                      owner
                                      wanted])))
      (check/invalid ["account"]))))

(defn check-place
  "Refuses a category or an account that the owner never had.
   - transaction: the transaction
   - owner: who they belong to
   - one: what has :category and :account"
  [transaction
   owner
   one]
  (let [{:keys [category account]} one]
    (or (check-category transaction owner category)
        (check-accounts transaction owner [account]))))

(defn check-open
  "Refuses to write in a closed month.
   - transaction: the transaction
   - owner: who the months belong to
   - months: the months"
  [transaction
   owner
   months]
  (when (and (seq months)
             (database/value transaction
                             ["SELECT EXISTS (SELECT 1 FROM archives
                                 WHERE owner_id = $1 AND month = ANY($2))"
                              owner
                              (into [] (distinct) months)]))
    (railway/failure :month-closed)))

(defn check-editable
  "Refuses entries when one of them does not exist or is archived.
   - transaction: the transaction
   - owner: who the entries belong to
   - ids: the identifiers, each one once"
  [transaction
   owner
   ids]
  (let [{:keys [found archived]}
        (database/row transaction
                      ["SELECT count(*) AS found,
                          coalesce(bool_or(archive_id IS NOT NULL), false)
                            AS archived
                        FROM transactions
                        WHERE owner_id = $1 AND id = ANY($2)"
                       owner
                       (vec ids)])]
    (cond
      archived                  (railway/failure :month-closed)
      (not= found (count ids)) (railway/failure :not-found))))
