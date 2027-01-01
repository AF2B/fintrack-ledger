(ns fintrack.ledger.store.accounts
  "Keeps the accounts and the transfers between them."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.store.change :as change]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

;; Accounts

(def ^:private account-columns
  "id, name, initial_cents, closing_day::bigint, due_day::bigint, removed")

(defn- account-of
  [{:keys [closing-day due-day removed] :as line}]
  (cond-> (-> (select-keys line [:id :name :initial-cents :balance-cents
                                 :scheduled-cents])
              (assoc :removed? removed))
    closing-day (assoc :card {:closing-day closing-day :due-day due-day})))

(defn- values-of
  [{:keys [initial-cents card] :as account}]
  [(:name account) initial-cents (:closing-day card) (:due-day card)])

(defn accounts
  "Returns every account with its position, by name, the removed ones included.
   - database: the database
   - owner: who they belong to
   - today: the last day that the balances count: a person compares them with
     what the bank shows today. A later transfer is scheduled"
  [database
   owner
   today]
  (->> (database/reading
        database
        #(database/rows
          %
          [(str "SELECT " account-columns ",
                   (initial_cents
                     + (SELECT coalesce(sum(CASE direction
                            WHEN $3 THEN amount_cents
                            ELSE -amount_cents
                          END), 0)
                        FROM transactions
                        WHERE owner_id = $1 AND account_id = accounts.id
                          AND occurred_on <= $2)
                     + (SELECT coalesce(sum(CASE to_account_id
                            WHEN accounts.id THEN amount_cents
                            ELSE -amount_cents
                          END), 0)
                        FROM transfers
                        WHERE owner_id = $1
                          AND accounts.id IN (from_account_id, to_account_id)
                          AND occurred_on <= $2)
                   )::bigint AS balance_cents,
                   (SELECT coalesce(sum(amount_cents), 0)
                    FROM transfers
                    WHERE owner_id = $1 AND to_account_id = accounts.id
                      AND occurred_on > $2
                   )::bigint AS scheduled_cents
                 FROM accounts
                 WHERE owner_id = $1
                 ORDER BY lower(name), id")
           owner
           today
           :income]))
       (mapv account-of)))

(defn create!
  "Records an account and returns it.
   - database: the database
   - owner: who it belongs to
   - written: the account"
  [database
   owner
   written]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [id (database/when-unique
           (railway/failure :duplicate)
           #(database/value transaction
                            (into ["INSERT INTO accounts (owner_id, name,
                                      initial_cents, closing_day, due_day)
                                    VALUES ($1, $2, $3, $4, $5)
                                    RETURNING id"
                                   owner]
                                  (values-of written))))]
       (assoc written :id id :removed? false)))))

(defn update!
  "Replaces the content of an account that is in use.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the account
   - written: the new content"
  [database
   owner
   id
   written]
  (change/change!
   database
   owner
   (fn [transaction]
     (database/when-unique
      (railway/failure :duplicate)
      #(change/change-one! transaction
                           (into ["UPDATE accounts
                                   SET name = $3, initial_cents = $4,
                                     closing_day = $5, due_day = $6
                                   WHERE owner_id = $1 AND id = $2
                                     AND NOT removed"
                                  owner
                                  id]
                                 (values-of written)))))))

(defn remove!
  "Takes an account out of use, and keeps its name for the entries that have it.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the account"
  [database
   owner
   id]
  (change/change! database
                  owner
                  #(change/change-one! %
                                       ["UPDATE accounts SET removed = true
                                         WHERE owner_id = $1 AND id = $2
                                           AND NOT removed"
                                        owner
                                        id])))

;; Transfers

(def ^:private transfers-of
  "SELECT id, from_account_id, to_account_id, amount_cents, occurred_on, note
   FROM transfers
   WHERE owner_id = $1")

(defn- transfer-of
  [{:keys [from-account-id to-account-id occurred-on] :as line}]
  (-> (select-keys line [:id :amount-cents :note])
      (assoc :from from-account-id :to to-account-id :date occurred-on)))

(def ^:private transfer-values
  (juxt :from :to :amount-cents :date :note))

(defn latest-transfers
  "Returns the transfers, the latest first.
   - database: the database
   - owner: who they belong to
   - limit: how many, at most"
  [database
   owner
   limit]
  (->> (database/reading
        database
        #(database/rows %
                        [(str transfers-of
                              " ORDER BY occurred_on DESC, id DESC LIMIT $2")
                         owner
                         limit]))
       (mapv transfer-of)))

(defn transfers-between
  "Returns the transfers after a day, until another one, by day.
   - database: the database
   - owner: who they belong to
   - after: the day before the first one
   - until: the last day"
  [database
   owner
   after
   until]
  (->> (database/reading
        database
        #(database/rows %
                        [(str transfers-of
                              " AND occurred_on > $2 AND occurred_on <= $3
                                ORDER BY occurred_on, id")
                         owner
                         after
                         until]))
       (mapv transfer-of)))

(defn- check-transfer
  "Refuses the accounts that the owner never had, and a closed month."
  [transaction
   owner
   {:keys [from to date]}]
  (or (change/check-accounts transaction owner [from to])
      (change/check-open transaction owner [(calendar/month-of date)])))

(defn- check-movable
  "Refuses a transfer that does not exist or is in a closed month."
  [transaction
   owner
   id]
  (if-let [day (database/value transaction
                               ["SELECT occurred_on FROM transfers
                                 WHERE owner_id = $1 AND id = $2"
                                owner
                                id])]
    (change/check-open transaction owner [(calendar/month-of day)])
    (railway/failure :not-found)))

(defn create-transfer!
  "Records a transfer. A repeated request records nothing.
   - database: the database
   - owner: who it belongs to
   - request: names the request, when the caller can repeat it, or nil
   - written: the transfer"
  [database
   owner
   request
   written]
  (let [all-values (into [owner request] (transfer-values written))]
    (change/change!
     database
     owner
     (fn [transaction]
       (cond
         (pos? (database/execute!
                transaction
                (into ["INSERT INTO transfers (owner_id, request_id,
                          from_account_id, to_account_id, amount_cents,
                          occurred_on, note)
                        VALUES ($1, $2, $3, $4, $5, $6, $7)
                        ON CONFLICT (owner_id, request_id)
                          WHERE request_id IS NOT NULL
                          DO NOTHING"]
                      all-values)))
         (check-transfer transaction owner written)

         (not (database/value
               transaction
               (into ["SELECT EXISTS (
                         SELECT 1 FROM transfers
                         WHERE owner_id = $1 AND request_id = $2
                           AND from_account_id = $3 AND to_account_id = $4
                           AND amount_cents = $5 AND occurred_on = $6
                           AND note = $7
                       )"]
                     all-values)))
         (railway/failure :already-sent))))))

(defn update-transfer!
  "Replaces the content of a transfer.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the transfer
   - written: the new content"
  [database
   owner
   id
   written]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (check-movable transaction owner id)
                      _ (check-transfer transaction owner written)]
       (change/change-one! transaction
                           (into ["UPDATE transfers
                                   SET from_account_id = $3, to_account_id = $4,
                                     amount_cents = $5, occurred_on = $6,
                                     note = $7
                                   WHERE owner_id = $1 AND id = $2"
                                  owner
                                  id]
                                 (transfer-values written)))))))

(defn delete-transfer!
  "Removes a transfer.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the transfer"
  [database
   owner
   id]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (check-movable transaction owner id)]
       (change/change-one! transaction
                           ["DELETE FROM transfers
                             WHERE owner_id = $1 AND id = $2"
                            owner
                            id])))))

;; Backup

(defn select-all
  "Returns every account, by name.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (mapv account-of
        (database/rows transaction
                       [(str "SELECT " account-columns "
                              FROM accounts
                              WHERE owner_id = $1
                              ORDER BY lower(name), id")
                        owner])))

(defn insert-all!
  "Records accounts as they are.
   - transaction: the transaction
   - owner: who they belong to
   - items: the accounts"
  [transaction
   owner
   items]
  (database/execute! transaction
                     ["INSERT INTO accounts (owner_id, id, name, initial_cents,
                         removed, closing_day, due_day)
                       SELECT $1, * FROM unnest($2::uuid[], $3::text[],
                         $4::bigint[], $5::boolean[], $6::bigint[],
                         $7::bigint[])"
                      owner
                      (mapv :id items)
                      (mapv :name items)
                      (mapv :initial-cents items)
                      (mapv :removed? items)
                      (mapv (comp :closing-day :card) items)
                      (mapv (comp :due-day :card) items)]))

(defn select-transfers
  "Returns every transfer, by day.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (mapv transfer-of
        (database/rows transaction
                       [(str transfers-of " ORDER BY occurred_on, id") owner])))

(defn insert-transfers!
  "Records transfers as they are.
   - transaction: the transaction
   - owner: who they belong to
   - items: the transfers"
  [transaction
   owner
   items]
  (database/execute! transaction
                     ["INSERT INTO transfers (owner_id, id, from_account_id,
                         to_account_id, amount_cents, occurred_on, note)
                       SELECT $1, * FROM unnest($2::uuid[], $3::uuid[],
                         $4::uuid[], $5::bigint[], $6::date[], $7::text[])"
                      owner
                      (mapv :id items)
                      (mapv :from items)
                      (mapv :to items)
                      (mapv :amount-cents items)
                      (mapv :date items)
                      (mapv :note items)]))
