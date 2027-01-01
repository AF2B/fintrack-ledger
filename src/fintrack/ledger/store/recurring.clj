(ns fintrack.ledger.store.recurring
  "Keeps the entries that repeat every month."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.direction :as direction]
   [fintrack.identifier :as identifier]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.recurring :as recurring]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(def ^:private values-of
  (juxt :description :category :direction :amount-cents :day :note :account))

(defn- recurring-of
  [{:keys [account-id last-month first-month] :as line}]
  (-> (select-keys line [:id :description :category :amount-cents :note :day])
      (assoc :direction (direction/parse (:direction line))
             :account account-id
             :applied-months (mapv calendar/month-of (:applied-months line))
             :first-month (some-> first-month calendar/month-of))
      entry/present
      (assoc :last-month (some-> last-month calendar/month-of))))

(defn select-all
  "Returns every recurring entry, by day and description.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (mapv recurring-of
        (database/rows transaction
                       ["SELECT id, description, category, direction,
                           amount_cents, note, account_id, day::bigint,
                           last_month, applied_months, first_month
                         FROM recurring_entries
                         WHERE owner_id = $1
                         ORDER BY day, description, id"
                        owner])))

(defn recurring
  "Returns every recurring entry, by day and description.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database #(select-all % owner)))

(defn- check-unique
  "Refuses an entry equal to another one, which a month would only receive once.
   - transaction: the transaction
   - owner: who they belong to
   - itself: the identifier of the entry, which does not count, or nil
   - one: the recurring entry"
  [transaction
   owner
   itself
   one]
  (when (database/value transaction
                        ["SELECT EXISTS (
                            SELECT 1 FROM recurring_entries
                            WHERE owner_id = $1 AND id <> $2
                              AND description = $3 AND category = $4
                              AND direction = $5 AND amount_cents = $6
                              AND day = $7
                              AND (account_id IS NULL OR $8::uuid IS NULL
                                OR account_id = $8)
                          )"
                         owner
                         (or itself identifier/nobody)
                         (:description one)
                         (:category one)
                         (:direction one)
                         (:amount-cents one)
                         (:day one)
                         (:account one)])
    (railway/failure :duplicate)))

(defn- mark-applied!
  [transaction
   owner
   id
   month]
  (database/execute! transaction
                     ["UPDATE recurring_entries
                       SET last_month = greatest(last_month, $3::date),
                         applied_months = ARRAY(
                           SELECT unnest(applied_months)
                           UNION SELECT $3::date
                           ORDER BY 1
                         )
                       WHERE owner_id = $1 AND id = $2"
                      owner
                      id
                      month]))

(defn- repeat-source!
  "Makes an entry the one that the recurring one has in its month, and returns
   that month.
   - transaction: the transaction
   - owner: who they belong to
   - id: the identifier of the recurring entry
   - source: the identifier of the entry to repeat"
  [transaction
   owner
   id
   source]
  (result/attempt
   ;; What is history changes nothing, not even in a month that is still open.
   [_ (change/check-editable transaction owner [source])]
    ;; The identifier of a deleted recurring entry stays in the entries that it
    ;; created.
    (let [{:keys [occurred-on repeated]}
          (database/row transaction
                        ["SELECT occurred_on, EXISTS (
                            SELECT 1 FROM recurring_entries
                            WHERE owner_id = $1
                              AND id = transactions.recurring_id
                          ) AS repeated
                          FROM transactions
                          WHERE owner_id = $1 AND id = $2"
                         owner
                         source])

          month (calendar/month-of occurred-on)]
      (if repeated
        (railway/failure :duplicate)
        (do
          (database/execute! transaction
                             ["UPDATE transactions
                               SET recurring_id = $3, recurring_month = $4
                               WHERE owner_id = $1 AND id = $2"
                              owner
                              source
                              id
                              month])
          (database/execute! transaction
                             ["UPDATE recurring_entries SET first_month = $3
                               WHERE owner_id = $1 AND id = $2"
                              owner
                              id
                              month])
          (mark-applied! transaction owner id month)
          month)))))

(defn create!
  "Records a recurring entry and returns it. It is refused when an equal one
   exists, or when its source already repeats.
   - database: the database
   - owner: who it belongs to
   - one: the recurring entry
   - source: the identifier of the entry that the person decided to repeat,
     which stays as the one of its month, or nil"
  [database
   owner
   one
   source]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [_     (change/check-place transaction owner one)
       _     (check-unique transaction owner nil one)
       id    (database/value transaction
                             (into ["INSERT INTO recurring_entries (owner_id,
                                       description, category, direction,
                                       amount_cents, day, note, account_id)
                                     VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
                                     RETURNING id"
                                    owner]
                                   (values-of one)))
       month (when source
               (repeat-source! transaction owner id source))]
       (cond-> (assoc one
                      :id id
                      :last-month month
                      :applied-months (if month [month] []))
         month (assoc :first-month month))))))

(defn update!
  "Replaces the content of a recurring entry. What it already created stays as
   it is.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the recurring entry
   - one: the new content"
  [database
   owner
   id
   one]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [_ (change/check-place transaction owner one)
       _ (change/change-one! transaction
                             (into ["UPDATE recurring_entries
                                     SET description = $3, category = $4,
                                       direction = $5, amount_cents = $6,
                                       day = $7, note = $8, account_id = $9
                                     WHERE owner_id = $1 AND id = $2"
                                    owner
                                    id]
                                   (values-of one)))]
       (check-unique transaction owner id one)))))

(defn delete!
  "Removes a recurring entry. What it already created stays.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the recurring entry"
  [database
   owner
   id]
  (change/change! database
                  owner
                  #(change/change-one! %
                                       ["DELETE FROM recurring_entries
                                         WHERE owner_id = $1 AND id = $2"
                                        owner
                                        id])))

(defn- apply-one!
  "Creates the entry of a month, unless the person typed it by hand, and returns
   how many were created. The entries of an imported file do not count: they are
   not in the month. The accounts compare as in entry/maybe-same-account?."
  [transaction
   owner
   month
   {:keys [id] :as one}]
  (let [created (database/execute!
                 transaction
                 (into ["INSERT INTO transactions (
                           owner_id, recurring_id, recurring_month, description,
                           category, direction, amount_cents, occurred_on, note,
                           account_id
                         )
                         SELECT $1, $2, $3, $4, $5, $6, $7, $8, $9, $10::uuid
                         WHERE NOT EXISTS (
                           SELECT 1 FROM transactions
                           WHERE owner_id = $1 AND description = $4
                             AND category = $5 AND direction = $6
                             AND amount_cents = $7 AND occurred_on = $8
                             AND archive_id IS NULL
                             AND (account_id IS NULL OR $10::uuid IS NULL
                               OR account_id = $10)
                         )
                         ON CONFLICT (owner_id, recurring_id, recurring_month)
                           WHERE recurring_id IS NOT NULL
                           DO NOTHING"
                        owner
                        id
                        month]
                       (line/values-of (recurring/entry-in month one))))]
    (mark-applied! transaction owner id month)
    created))

(defn apply!
  "Creates the entries of a month, and returns how many. Applying twice creates
   nothing.
   - database: the database
   - owner: who they belong to
   - month: the month
   - only: the identifier of the only one to apply, whatever the month, or nil
     for all that already started"
  [database
   owner
   month
   only]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [_      (change/check-open transaction owner [month])
       chosen (let [known (select-all transaction owner)]
                (if only
                  (or (seq (filter #(= only (:id %)) known))
                      (railway/failure :not-found))
                  (filter #(recurring/started? month %) known)))]
       (transduce (map #(apply-one! transaction owner month %)) + chosen)))))

(defn- complete-applied!
  "Finds the months that an older backup does not tell."
  [transaction owner]
  (database/execute! transaction
                     ["UPDATE recurring_entries AS recurring
                       SET applied_months = ARRAY(
                         SELECT recurring.last_month
                         UNION
                         SELECT recurring_month FROM transactions
                         WHERE owner_id = $1 AND recurring_id = recurring.id
                         ORDER BY 1
                       )
                       WHERE owner_id = $1 AND last_month IS NOT NULL
                         AND applied_months = '{}'"
                      owner]))

(defn insert-all!
  "Records recurring entries as they are, after the entries that they created.
   - transaction: the transaction
   - owner: who they belong to
   - items: the recurring entries"
  [transaction
   owner
   items]
  (let [;; An array of arrays must have all of them with the same length.
        places  (range (count items))
        applied (for [[place {:keys [applied-months]}] (map vector places items)
                      month                            applied-months]
                  [place month])]
    (database/execute!
     transaction
     ["INSERT INTO recurring_entries (
         owner_id, id, last_month, first_month, applied_months, description,
         category, direction, amount_cents, day, note, account_id
       )
       SELECT $1, id, last_month, first_month,
         ARRAY(SELECT month
               FROM unnest($13::bigint[], $14::date[]) AS applied (item, month)
               WHERE item = place),
         description, category, direction, amount_cents, day, note, account_id
       FROM unnest(
         $2::uuid[], $3::date[], $4::date[], $5::text[], $6::text[], $7::text[],
         $8::bigint[], $9::bigint[], $10::text[], $11::uuid[], $12::bigint[]
       ) AS item (
         id, last_month, first_month, description, category, direction,
         amount_cents, day, note, account_id, place
       )"
      owner
      (mapv :id items)
      (mapv :last-month items)
      (mapv :first-month items)
      (mapv :description items)
      (mapv :category items)
      (mapv :direction items)
      (mapv :amount-cents items)
      (mapv :day items)
      (mapv :note items)
      (mapv :account items)
      (vec places)
      (mapv first applied)
      (mapv second applied)])
    (complete-applied! transaction owner)))
