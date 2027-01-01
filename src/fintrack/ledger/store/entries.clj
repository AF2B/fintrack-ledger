(ns fintrack.ledger.store.entries
  "Keeps the entries."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.category :as category]
   [fintrack.direction :as direction]
   [fintrack.identifier :as identifier]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

;; Reading

(defn of-months
  "Returns every entry of a sequence of months, by day.
   - database: the database
   - owner: who they belong to
   - start: the first month
   - end: the last one"
  [database
   owner
   start
   end]
  (let [[start-day end-day] (line/days-of start end)]
    (database/reading database
                      #(line/select %
                                    owner
                                    (str "AND occurred_on BETWEEN $2 AND $3"
                                         " AND "
                                         line/in-months
                                         " ORDER BY occurred_on, id")
                                    start-day
                                    end-day))))

(defn of-month
  "Returns every entry of a month, by day.
   - database: the database
   - owner: who they belong to
   - month: the month"
  [database
   owner
   month]
  (of-months database owner month month))

(defn of-every-month
  "Returns every entry of every month, the newest first.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database
                    #(line/select %
                                  owner
                                  (str "AND " line/in-months
                                       " ORDER BY occurred_on DESC, id"))))

(defn of-accounts
  "Returns the entries of some accounts in a sequence of months, by day.
   - database: the database
   - owner: who they belong to
   - accounts: the identifiers of the accounts
   - months: the first and the last month"
  [database
   owner
   accounts
   months]
  (let [[start end]         months
        [start-day end-day] (line/days-of start end)]
    (database/reading database
                      #(line/select %
                                    owner
                                    "AND account_id = ANY($2)
                                       AND occurred_on BETWEEN $3 AND $4
                                     ORDER BY occurred_on, id"
                                    (vec accounts)
                                    start-day
                                    end-day))))

(defn archived
  "Returns every archived entry, by day.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database
                    #(line/select %
                                  owner
                                  "AND archive_id IS NOT NULL
                                   ORDER BY occurred_on, id")))

(defn months
  "Returns every month that has entries, the latest first.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (->> (database/reading
        database
        ;; The cast avoids the time zone that date_trunc gives to a plain date.
        #(database/rows %
                        [(str "SELECT DISTINCT
                                 date_trunc('month',
                                 occurred_on::timestamp)::date
                                   AS month
                               FROM transactions
                               WHERE owner_id = $1 AND " line/in-months "
                               ORDER BY month DESC")
                         owner]))
       (mapv (comp calendar/month-of :month))))

(defn balance-before
  "Returns what the accounts started with, and what is left of everything
   recorded before a month and of every imported file.

   The removed accounts count too: their entries stay. An imported entry is in
   no month, whatever its day is: left out here, it would only count when the
   month turns.
   - database: the database
   - owner: who the entries belong to
   - month: the month"
  [database
   owner
   month]
  (database/reading
   database
   #(database/value %
                    [(str "SELECT (
                             (SELECT coalesce(sum(CASE direction
                                 WHEN $3 THEN amount_cents
                                 ELSE -amount_cents
                               END), 0)
                              FROM transactions
                              WHERE owner_id = $1
                                AND (occurred_on < $2 OR NOT " line/in-months
                          "))
                             + (SELECT coalesce(sum(initial_cents), 0)
                                FROM accounts
                                WHERE owner_id = $1)
                           )::bigint AS balance_cents")
                     owner
                     month
                     :income])))

(defn living-cost
  "Returns what each month spent besides installments and recurring entries,
   which tell it themselves.
   - database: the database
   - owner: who the entries belong to
   - start: the first month
   - end: the last one"
  [database
   owner
   start
   end]
  (let [[start-day end-day] (line/days-of start end)]
    (->> (database/reading
          database
          #(database/rows
            %
            [(str "SELECT date_trunc('month', occurred_on::timestamp)::date
                     AS month,
                     sum(amount_cents)::bigint AS spent_cents
                   FROM transactions
                   WHERE owner_id = $1 AND occurred_on BETWEEN $2 AND $3
                     AND direction = $4
                     AND plan_id IS NULL AND recurring_id IS NULL
                     AND " line/in-months "
                   GROUP BY 1")
             owner
             start-day
             end-day
             :expense]))
         (into {} (map (juxt (comp calendar/month-of :month) :spent-cents))))))

(defn category-uses
  "Returns how often the owner gave each category to each description. An entry
   without a category of its own teaches nothing.
   - database: the database
   - owner: who the entries belong to"
  [database owner]
  (->> (database/reading
        database
        #(database/rows %
                        ["SELECT description, direction, category,
                            count(*) AS count, max(occurred_on) AS last_use
                          FROM transactions
                          WHERE owner_id = $1 AND category <> $2
                          GROUP BY description, direction, category"
                         owner
                         category/other]))
       (mapv #(update % :direction direction/parse))))

;; Recording

(defn check-repeated
  "Returns what an earlier request with the same name recorded, or the failure
   of one that asked for something else.
   - recorded: the entries of the earlier request, in order, empty when this is
     the first
   - wanted: the entries that this one asks for"
  [recorded wanted]
  (if (and (seq recorded)
           (not= wanted (map entry/unrecorded recorded)))
    (railway/failure :already-sent)
    recorded))

(defn create!
  "Records an entry and returns it. A repeated request gives what the first one
   recorded.
   - database: the database
   - owner: who it belongs to
   - request: names the request, when the caller can repeat it, or nil
   - one: the entry"
  [database
   owner
   request
   one]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [recorded (check-repeated (when request
                                  (line/select transaction
                                               owner
                                               "AND request_id = $2"
                                               request))
                                [one])]
       (or (first recorded)
           (result/attempt
            [_ (change/check-place transaction owner one)
             _ (change/check-open transaction owner [(entry/month-of one)])]
             (assoc one
                    :id
                    (line/insert-one! transaction
                                      owner
                                      (assoc one :request-id request)))))))))

(defn- batch-keys
  "Gives each entry of a request a key of its own, always the same."
  [request places]
  (mapv #(identifier/named request %) (range places)))

(defn- find-batch
  "The key after the last one tells whether the first request had more entries."
  [transaction
   owner
   request
   entries]
  (line/select transaction
               owner
               "AND request_id = ANY($2)
                ORDER BY array_position($2, request_id)"
               (batch-keys request (inc (count entries)))))

(defn create-batch!
  "Records every entry, or none. A repeated request records nothing.
   - database: the database
   - owner: who they belong to
   - request: names the request, when the caller can repeat it, or nil
   - entries: the entries"
  [database
   owner
   request
   entries]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [recorded (check-repeated (when request
                                  (find-batch transaction
                                              owner
                                              request
                                              entries))
                                entries)]
       (when (empty? recorded)
         (result/attempt
          [_ (result/attempt-all #(change/check-category transaction owner %)
                                 (into #{} (map :category) entries))
           _ (change/check-accounts transaction owner (map :account entries))
           _ (change/check-open transaction owner (map entry/month-of entries))]
           (line/insert! transaction
                         owner
                         (if request
                           (map #(assoc %1 :request-id %2)
                                entries
                                (batch-keys request (count entries)))
                           entries))))))))

;; Changing

(defn update!
  "Replaces the content of an entry.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the entry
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
       _ (change/check-editable transaction owner [id])
       _ (change/check-open transaction owner [(entry/month-of one)])]
       (change/change-one! transaction
                           (into ["UPDATE transactions
                                   SET description = $3, category = $4,
                                     direction = $5, amount_cents = $6,
                                     occurred_on = $7, note = $8,
                                     account_id = $9
                                   WHERE owner_id = $1 AND id = $2"
                                  owner
                                  id]
                                 (line/values-of one)))))))

(defn set-category!
  "Moves entries to a category: all of them, or none.
   - database: the database
   - owner: who they belong to
   - ids: the identifiers, each one once
   - code: the code of the category"
  [database
   owner
   ids
   code]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (change/check-category transaction owner code)
                      _ (change/check-editable transaction owner ids)]
       (change/change-one! transaction
                           ["UPDATE transactions SET category = $3
                             WHERE owner_id = $1 AND id = ANY($2)"
                            owner
                            ids
                            code])))))

(defn set-account!
  "Moves entries to an account, or to none: all of them, or none.
   - database: the database
   - owner: who they belong to
   - ids: the identifiers, each one once
   - account: the identifier of the account, or nil"
  [database
   owner
   ids
   account]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (change/check-accounts transaction owner [account])
                      _ (change/check-editable transaction owner ids)]
       (change/change-one! transaction
                           ["UPDATE transactions SET account_id = $3
                             WHERE owner_id = $1 AND id = ANY($2)"
                            owner
                            ids
                            account])))))

;; A deleted entry may come back while it is recent.

(defn forget-deleted!
  "Forgets the deleted entries: none can come back.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (database/execute! transaction
                     ["DELETE FROM deleted_transactions WHERE owner_id = $1"
                      owner]))

(defn- forget-old!
  [transaction owner]
  (database/execute! transaction
                     ["DELETE FROM deleted_transactions
                       WHERE owner_id = $1
                         AND deleted_at < now() - interval '10 minutes'"
                      owner]))

(defn- move-lines!
  "Moves entries from one table to the other, with every link."
  [transaction
   owner
   ids
   source
   target]
  (database/execute! transaction
                     [(str "WITH gone AS (
                              DELETE FROM " source "
                              WHERE owner_id = $1 AND id = ANY($2)
                              RETURNING *
                            )
                            INSERT INTO " target " (" line/open-columns ")
                            SELECT " line/open-columns " FROM gone")
                      owner
                      ids]))

(defn delete!
  "Removes entries: all of them, or none. `take-back!` undoes it while they are
   recent.
   - database: the database
   - owner: who they belong to
   - ids: the identifiers, each one once"
  [database
   owner
   ids]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (change/check-editable transaction owner ids)]
       (forget-old! transaction owner)
       (move-lines! transaction
                    owner
                    ids
                    "transactions"
                    "deleted_transactions")))))

(defn take-back!
  "Takes back entries that were deleted a moment ago: all of them, or none. The
   place of one may be taken by now.
   - database: the database
   - owner: who they belong to
   - ids: the identifiers, each one once"
  [database
   owner
   ids]
  (change/change!
   database
   owner
   (fn [transaction]
     (forget-old! transaction owner)
     (let [days (map :occurred-on
                     (database/rows transaction
                                    ["SELECT occurred_on
                                      FROM deleted_transactions
                                      WHERE owner_id = $1 AND id = ANY($2)"
                                     owner
                                     ids]))]
       (if (not= (count days) (count ids))
         (railway/failure :not-found)
         (result/attempt [_ (change/check-open transaction
                                               owner
                                               (map calendar/month-of days))]
           (database/when-unique (railway/failure :duplicate)
                                 #(move-lines! transaction
                                               owner
                                               ids
                                               "deleted_transactions"
                                               "transactions"))))))))

(defn clear!
  "Removes every entry that is not archived, and the memory of every change. The
   recurring ones that were among them may be applied, and are expected, again.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (change/change!
   database
   owner
   (fn [transaction]
     (change/forget-changes! transaction owner)
     (forget-deleted! transaction owner)
     (database/execute! transaction
                        ["DELETE FROM transactions
                          WHERE owner_id = $1 AND archive_id IS NULL"
                         owner])
     ;; Only the months that are archived stay.
     (database/execute! transaction
                        ["UPDATE recurring_entries AS recurring
                          SET last_month = (
                              SELECT max(recurring_month) FROM transactions
                              WHERE owner_id = $1
                                AND recurring_id = recurring.id
                            ),
                            applied_months = ARRAY(
                              SELECT recurring_month FROM transactions
                              WHERE owner_id = $1
                                AND recurring_id = recurring.id
                              ORDER BY 1
                            )
                          WHERE owner_id = $1 AND last_month IS NOT NULL"
                         owner]))))
