(ns fintrack.ledger.store.journal
  "Reads what the database kept about each change of the entries, and undoes
   it."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(def ^:private max-examples
  "How many entries of an action a person sees."
  5)

(defn known-since
  "Returns from when on the changes of a person are known.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database
                    #(database/value %
                                     ["SELECT greatest(
                                         now() - interval '1 year',
                                         (SELECT known_since FROM entry_journals
                                          WHERE owner_id = $1)
                                       ) AS known_since"
                                      owner])))

(def ^:private entry-columns
  "The columns of an entry in a line called past."
  "past.description, past.category, past.direction, past.amount_cents,
   past.occurred_on, past.note, past.account_id")

;; A month at two instants

(def ^:private first-changes
  "The first change of each entry after an instant tells how it was then."
  "SELECT DISTINCT ON (transaction_id) transaction_id, before
   FROM entry_changes
   WHERE owner_id = $1 AND changed_at >= $2
   ORDER BY transaction_id, sequence")

(defn- past-since
  [transaction
   owner
   instant]
  {:existing (mapv line/recorded-of
                   (database/rows
                    transaction
                    [(str "SELECT past.id, " entry-columns ", past.plan_id,
                             past.installment_number::bigint,
                             past.installment_count::bigint
                           FROM (" first-changes ") AS change
                           CROSS JOIN LATERAL jsonb_populate_record(
                             NULL::transactions, change.before
                           ) AS past
                           WHERE change.before IS NOT NULL")
                     owner
                     instant]))
   :absent   (mapv :transaction-id
                   (database/rows
                    transaction
                    [(str "SELECT transaction_id
                           FROM (" first-changes ") AS change
                           WHERE before IS NULL")
                     owner
                     instant]))})

(defn instants
  "Returns what tells how a month was at two instants, all of it read at the
   same moment: the :past-first and the :past-second, and the :current entries,
   which are the ones of the month now and the ones that changed since the first
   instant.
   - database: the database
   - owner: who they belong to
   - month: the month
   - start: the first instant
   - end: the second one, or nil for now"
  [database
   owner
   month
   start
   end]
  (let [[start-day end-day] (line/days-of month month)]
    (database/reading
     database
     (fn [transaction]
       (let [past-first (past-since transaction owner start)
             touched    (into (mapv :id (:existing past-first))
                              (:absent past-first))]
         {:past-first  past-first
          :past-second (if end
                         (past-since transaction owner end)
                         {:existing [] :absent []})
          :current     (line/select
                        transaction
                        owner
                        (str "AND (occurred_on BETWEEN $2 AND $3
                                OR id = ANY($4))
                              AND " line/in-months)
                        start-day
                        end-day
                        touched)})))))

;; Actions

(def ^:private touched-entries
  "Every entry of the actions of a page, before and after each one. What came
   after is what the next change found, or the entry of now."
  "WITH page AS (
     SELECT action_id, min(sequence) AS place
     FROM entry_changes
     WHERE owner_id = $1
     GROUP BY action_id
     HAVING $2::bigint IS NULL OR min(sequence) < $2
     ORDER BY place DESC
     LIMIT $3
   ), touched AS (
     SELECT page.action_id, page.place, change.transaction_id,
       change.changed_at, change.before, later.sequence IS NOT NULL AS is_old,
       CASE
         WHEN later.sequence IS NOT NULL THEN later.before
         WHEN line.id IS NOT NULL THEN to_jsonb(line)
       END AS after,
       row_number() OVER (
         PARTITION BY page.action_id ORDER BY change.sequence
       ) AS position
     FROM page
     JOIN entry_changes AS change
       ON change.owner_id = $1 AND change.action_id = page.action_id
     LEFT JOIN LATERAL (
       SELECT sequence, before
       FROM entry_changes
       WHERE owner_id = $1 AND transaction_id = change.transaction_id
         AND sequence > change.sequence
       ORDER BY sequence
       LIMIT 1
     ) AS later ON true
     LEFT JOIN transactions AS line
       ON line.owner_id = $1 AND line.id = change.transaction_id
   ) ")

(defn- examples
  "Returns some entries of each action of a page, before and after it."
  [transaction values-of-page]
  (->> (database/rows
        transaction
        (into [(str touched-entries "
                 SELECT touched.action_id, touched.transaction_id,
                   side.is_before, " entry-columns "
                 FROM touched
                 CROSS JOIN LATERAL (
                   VALUES (true, touched.before), (false, touched.after)
                 ) AS side (is_before, content)
                 CROSS JOIN LATERAL jsonb_populate_record(
                   NULL::transactions, side.content
                 ) AS past
                 WHERE touched.position <= $4 AND side.content IS NOT NULL")]
              (conj values-of-page max-examples)))
       (reduce (fn [found {:keys [action-id transaction-id is-before] :as line}]
                 (update-in found
                            [action-id transaction-id]
                            assoc
                            :id transaction-id
                            (if is-before :before :after) (line/entry-of line)))
               {})))

(defn actions
  "Returns the latest actions, from the newest. Each one has its :id, its
   :place, when it was, :at, how many entries it :created, :changed and
   :removed, some of its :entries, and :can-undo?, which tells that no later
   action touched them.
   - database: the database
   - owner: who they belong to
   - before: only the ones before this place, or nil
   - limit: how many, at most"
  [database
   owner
   before
   limit]
  (database/reading
   database
   (fn [transaction]
     (let [values-of-page [owner before limit]
           by-action      (examples transaction values-of-page)]
       (mapv (fn [{:keys [action-id can-undo] :as line}]
               (-> (select-keys line [:place :at :created :changed :removed])
                   (assoc :id action-id
                          :can-undo? can-undo
                          :entries (->> (vals (by-action action-id))
                                        (sort-by (comp str :id))
                                        vec))))
             (database/rows
              transaction
              (into [(str touched-entries "
                       SELECT action_id, place, min(changed_at) AS at,
                         count(*) FILTER (WHERE before IS NULL) AS created,
                         count(*) FILTER (
                           WHERE before IS NOT NULL AND after IS NOT NULL
                         ) AS changed,
                         count(*) FILTER (WHERE after IS NULL) AS removed,
                         NOT bool_or(is_old) AS can_undo
                       FROM touched
                       GROUP BY action_id, place
                       ORDER BY place DESC")]
                    values-of-page)))))))

;; Undoing

(def ^:private places-statement
  "The days of the entries of an action, before it and now."
  "SELECT (before ->> 'occurred_on')::date AS day FROM entry_changes
   WHERE owner_id = $1 AND action_id = $2 AND before IS NOT NULL
   UNION
   SELECT occurred_on FROM transactions
   WHERE owner_id = $1 AND id IN (
     SELECT transaction_id FROM entry_changes
     WHERE owner_id = $1 AND action_id = $2
   )")

(def ^:private expect-again
  "A month that received a recurring entry by this action expects it again. An
   entry that was there before, and that an action only brought back, changes
   nothing."
  "UPDATE recurring_entries AS recurring
   SET applied_months = kept.months,
     last_month = (SELECT max(month) FROM unnest(kept.months) AS month)
   FROM (
     SELECT known.id, ARRAY(
       SELECT unnest(known.applied_months)
       EXCEPT
       SELECT line.recurring_month
       FROM transactions AS line
       JOIN entry_changes AS change
         ON change.owner_id = $1 AND change.transaction_id = line.id
       WHERE line.owner_id = $1 AND line.recurring_id = known.id
         AND change.action_id = $2 AND change.before IS NULL
         AND NOT EXISTS (
           SELECT FROM entry_changes AS earlier
           WHERE earlier.owner_id = $1 AND earlier.transaction_id = line.id
             AND earlier.sequence < change.sequence
         )
       ORDER BY 1
     ) AS months
     FROM recurring_entries AS known
     WHERE known.owner_id = $1
   ) AS kept
   WHERE recurring.owner_id = $1 AND recurring.id = kept.id
     AND recurring.applied_months <> kept.months")

(def ^:private remove-created
  "DELETE FROM transactions
   WHERE owner_id = $1 AND id IN (
     SELECT transaction_id FROM entry_changes
     WHERE owner_id = $1 AND action_id = $2 AND before IS NULL
   )")

(def ^:private put-back-changed
  "The links to a request or to a recurring entry are not a part of any change:
   an entry keeps the ones that it has now."
  "UPDATE transactions
   SET description = past.description, category = past.category,
     direction = past.direction, amount_cents = past.amount_cents,
     occurred_on = past.occurred_on, note = past.note,
     account_id = past.account_id, plan_id = past.plan_id,
     installment_number = past.installment_number,
     installment_count = past.installment_count
   FROM entry_changes AS change
   CROSS JOIN LATERAL jsonb_populate_record(
     NULL::transactions, change.before
   ) AS past
   WHERE change.owner_id = $1 AND change.action_id = $2
     AND change.before IS NOT NULL
     AND transactions.owner_id = $1 AND transactions.id =
     change.transaction_id")

(def ^:private put-back-removed
  (str "INSERT INTO transactions (" line/open-columns ")
        SELECT " line/open-columns "
        FROM (
          SELECT past.*
          FROM entry_changes AS change
          CROSS JOIN LATERAL jsonb_populate_record(
            NULL::transactions, change.before
          ) AS past
          WHERE change.owner_id = $1 AND change.action_id = $2
            AND change.before IS NOT NULL
            AND NOT EXISTS (
              SELECT FROM transactions
              WHERE owner_id = $1 AND id = change.transaction_id
            )
        ) AS past"))

(def ^:private forget-deletion
  "What came back is no longer deleted."
  "DELETE FROM deleted_transactions
   WHERE owner_id = $1 AND id IN (
     SELECT transaction_id FROM entry_changes
     WHERE owner_id = $1 AND action_id = $2
   )")

(def ^:private mark-applied
  "A recurring entry that came back is in its month."
  "UPDATE recurring_entries AS recurring
   SET applied_months = ARRAY(
       SELECT unnest(recurring.applied_months)
       UNION SELECT unnest(back.months)
       ORDER BY 1
     ),
     last_month = greatest(
       recurring.last_month,
       (SELECT max(month) FROM unnest(back.months) AS month)
     )
   FROM (
     SELECT line.recurring_id, array_agg(line.recurring_month) AS months
     FROM transactions AS line
     JOIN entry_changes AS change
       ON change.owner_id = $1 AND change.transaction_id = line.id
     WHERE line.owner_id = $1 AND line.recurring_id IS NOT NULL
       AND change.action_id = $2 AND change.before IS NOT NULL
     GROUP BY line.recurring_id
   ) AS back
   WHERE recurring.owner_id = $1 AND recurring.id = back.recurring_id")

(defn- check-undo
  "Refuses an action that is not there, one that a later action touched, which
   would be lost, and a closed month."
  [transaction
   owner
   action-id]
  (let [{:keys [changes old]}
        (database/row transaction
                      ["SELECT count(*) AS changes, coalesce(bool_or(EXISTS (
                            SELECT FROM entry_changes AS later
                            WHERE later.owner_id = $1
                              AND later.transaction_id = change.transaction_id
                              AND later.sequence > change.sequence
                          )), false) AS old
                        FROM entry_changes AS change
                        WHERE owner_id = $1 AND action_id = $2"
                       owner
                       action-id])]
    (cond
      (zero? changes) (railway/failure :not-found)
      old             (railway/failure :changed-since)
      :else           (->> [places-statement owner action-id]
                           (database/rows transaction)
                           (map (comp calendar/month-of :day))
                           (change/check-open transaction owner)))))

(defn undo!
  "Puts the entries of an action back as they were before it. It is one more
   action, so it can be undone too. It is refused when another one touched the
   same entries since then: that one would be lost.
   - database: the database
   - owner: who they belong to
   - action-id: the identifier of the action"
  [database
   owner
   action-id]
  (change/change!
   database
   owner
   (fn [transaction]
     (let [run-step! (fn [statement]
                       (database/when-unique
                        (railway/failure :duplicate)
                        #(database/execute! transaction
                                            [statement owner action-id])))]
       (result/attempt
        [_        (check-undo transaction owner action-id)
         _        (result/attempt-all run-step!
                                      [expect-again
                                       remove-created
                                       put-back-changed])
         returned (run-step! put-back-removed)]
         (when (pos? returned)
           (result/attempt-all run-step! [forget-deletion mark-applied])))))))
