(ns fintrack.ledger.store.backup
  "Reads and replaces everything that an owner has."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.store.accounts :as accounts]
   [fintrack.ledger.store.archives :as archives]
   [fintrack.ledger.store.categories :as categories]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.coupons :as coupons]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.ledger.store.line :as line]
   [fintrack.ledger.store.receipts :as receipts]
   [fintrack.ledger.store.recurring :as recurring]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(defn- link-of
  [{:keys [archive-id recurring-id recurring-month]}]
  (cond-> {}
    archive-id   (assoc :archive-id archive-id)
    recurring-id (assoc :recurring-id recurring-id
                        :recurring-month (calendar/month-of recurring-month))))

(defn- select-transactions
  "Returns every entry with its links. Both statements see the same data in the
   same order."
  [transaction owner]
  (mapv merge
        (line/select transaction owner "ORDER BY occurred_on, id")
        (map link-of
             (database/rows transaction
                            ["SELECT archive_id, recurring_id, recurring_month
                              FROM transactions
                              WHERE owner_id = $1
                              ORDER BY occurred_on, id"
                             owner]))))

(defn backup
  "Returns everything that the owner has, as of a single moment.
   - database: the database
   - owner: who it belongs to"
  [database owner]
  (database/reading
   database
   (fn [transaction]
     {:categories   (categories/select-all transaction owner)
      :recurring    (recurring/select-all transaction owner)
      :accounts     (accounts/select-all transaction owner)
      :transfers    (accounts/select-transfers transaction owner)
      :archives     (archives/select-all transaction owner)
      :transactions (select-transactions transaction owner)
      :receipts     (receipts/select-all transaction owner)
      :coupons      (coupons/select-all transaction owner)})))

(def ^:private tables
  "Every table, in an order that the links accept to delete from."
  ["receipts" "coupons" "transactions" "archives" "recurring_entries"
   "categories" "transfers" "accounts"])

(defn- delete-all!
  [transaction owner]
  (change/forget-changes! transaction owner)
  (entries/forget-deleted! transaction owner)
  (doseq [table tables]
    (database/execute! transaction
                       [(str "DELETE FROM " table " WHERE owner_id = $1")
                        owner])))

(def ^:private steps
  "How each list is recorded, in an order that the links accept. Some months of
   the recurring entries come from the entries."
  [["categories" :categories categories/insert-all!]
   ["accounts" :accounts accounts/insert-all!]
   ["transfers" :transfers accounts/insert-transfers!]
   ["archives" :archives archives/insert-all!]
   ["receipts" :receipts receipts/insert-all!]
   ["coupons" :coupons coupons/insert-all!]
   ["transactions" :transactions line/insert!]
   ["recurring_entries" :recurring recurring/insert-all!]])

(defn- replacing
  [owner content]
  (fn [transaction]
    (delete-all! transaction owner)
    (result/attempt-all
     (fn [[table part insert!]]
       ;; A repeated key is the only thing that the check of the items lets
       ;; through.
       (database/when-unique (check/invalid [table])
                             #(insert! transaction owner (part content))))
     steps)))

(defn restore!
  "Replaces everything that the owner has.
   - database: the database
   - owner: who it belongs to
   - content: a backup that was checked"
  [database
   owner
   content]
  (change/change! database owner (replacing owner content)))

(defn try-restore
  "Finds out whether a backup can be restored, and changes nothing.
   - database: the database
   - owner: who it belongs to
   - content: a backup that was checked"
  [database
   owner
   content]
  (change/try-change database owner (replacing owner content)))
