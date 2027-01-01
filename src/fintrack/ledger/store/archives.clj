(ns fintrack.ledger.store.archives
  "Keeps the closed months and the imported files."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.direction :as direction]
   [fintrack.ledger.archive :as archive]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(defn select-all
  "Returns every archive, by name.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (mapv (fn [one]
          (update one :month #(some-> % calendar/month-of)))
        (database/rows transaction
                       ["SELECT id, name, origin, month, registered_on
                         FROM archives
                         WHERE owner_id = $1
                         ORDER BY name"
                        owner])))

(defn archives
  "Returns every archive, by name.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database #(select-all % owner)))

(defn totals
  "Returns what the archived entries add up to, as fintrack.ledger.archive reads
   it.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (->> (database/reading
        database
        #(database/rows %
                        ["SELECT archive_id,
                            date_trunc('month', occurred_on::timestamp)::date
                              AS month,
                            category, direction,
                            sum(amount_cents)::bigint AS amount_cents,
                            count(*) AS count
                          FROM transactions
                          WHERE owner_id = $1 AND archive_id IS NOT NULL
                          GROUP BY 1, 2, 3, 4"
                         owner]))
       (mapv #(-> %
                  (update :month calendar/month-of)
                  (update :direction direction/parse)))))

(defn- insert-archive!
  [transaction
   owner
   {:keys [origin month registered-on] :as one}]
  (database/when-unique
   (railway/failure :duplicate)
   #(database/value transaction
                    ["INSERT INTO archives (owner_id, name, origin, month,
                        registered_on)
                      VALUES ($1, $2, $3, $4, $5)
                      RETURNING id"
                     owner
                     (:name one)
                     origin
                     month
                     registered-on])))

(defn- delete-archive!
  [transaction
   owner
   id]
  (database/execute! transaction
                     ["DELETE FROM archives WHERE owner_id = $1 AND id = $2"
                      owner
                      id]))

(defn- delete-with-entries!
  [transaction
   owner
   id]
  (database/execute! transaction
                     ["DELETE FROM transactions
                       WHERE owner_id = $1 AND archive_id = $2"
                      owner
                      id])
  (delete-archive! transaction owner id))

;; Months

(defn close-month!
  "Archives every entry of a month, which then never changes. An imported file
   may already have the name of the archive.
   - database: the database
   - owner: who the month belongs to
   - month: the month
   - today: today"
  [database
   owner
   month
   today]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [_  (change/check-open transaction owner [month])
       id (insert-archive! transaction
                           owner
                           {:name          (archive/closing-name month)
                            :origin        archive/closed
                            :month         month
                            :registered-on today})]
       (when (zero? (database/execute!
                     transaction
                     (into ["UPDATE transactions SET archive_id = $2
                             WHERE owner_id = $1 AND archive_id IS NULL
                               AND occurred_on BETWEEN $3 AND $4"
                            owner
                            id]
                           (line/days-of month month))))
         (railway/failure :month-empty))))))

(defn reopen-month!
  "Makes the entries of a closed month editable again.
   - database: the database
   - owner: who the month belongs to
   - month: the month"
  [database
   owner
   month]
  (change/change!
   database
   owner
   (fn [transaction]
     (if-let [id (database/value transaction
                                 ["SELECT id FROM archives
                                   WHERE owner_id = $1 AND month = $2"
                                  owner
                                  month])]
       (do
         (database/execute! transaction
                            ["UPDATE transactions SET archive_id = NULL
                              WHERE owner_id = $1 AND archive_id = $2"
                             owner
                             id])
         (delete-archive! transaction owner id))
       (railway/failure :not-found)))))

;; Files

(defn- import-file!
  [transaction
   owner
   today
   {:keys [entries] :as file}]
  (let [previous (database/value transaction
                                 ["SELECT id FROM archives
                                   WHERE owner_id = $1 AND name = $2
                                     AND origin = $3"
                                  owner
                                  (:name file)
                                  archive/imported])]
    (when previous
      (delete-with-entries! transaction owner previous))
    (result/attempt [id (insert-archive! transaction
                                         owner
                                         {:name          (:name file)
                                          :origin        archive/imported
                                          :registered-on today})]
      (line/insert! transaction
                    owner
                    (map #(assoc % :archive-id id) entries)))))

(defn import-files!
  "Archives every file, or none. A file replaces the import that has the same
   name, and a closed month may already have it.
   - database: the database
   - owner: who they belong to
   - files: maps of :name and :entries
   - today: today"
  [database
   owner
   files
   today]
  (change/change! database
                  owner
                  (fn [transaction]
                    (result/attempt-all
                     #(import-file! transaction owner today %)
                     files))))

(defn delete-import!
  "Removes an imported file with its entries. A closed month can only be
   reopened.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the archive"
  [database
   owner
   id]
  (change/change!
   database
   owner
   (fn [transaction]
     (let [origin (database/value transaction
                                  ["SELECT origin FROM archives
                                    WHERE owner_id = $1 AND id = $2"
                                   owner
                                   id])]
       (cond
         (nil? origin)             (railway/failure :not-found)
         (= archive/closed origin) (railway/failure :month-closed)
         :else                     (delete-with-entries! transaction
                                                         owner
                                                         id))))))

(defn clear!
  "Removes every archive with its entries, and the memory of every change.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (change/change!
   database
   owner
   (fn [transaction]
     (change/forget-changes! transaction owner)
     (database/execute! transaction
                        ["DELETE FROM transactions
                          WHERE owner_id = $1 AND archive_id IS NOT NULL"
                         owner])
     (database/execute! transaction
                        ["DELETE FROM archives WHERE owner_id = $1" owner]))))

(defn insert-all!
  "Records archives as they are.
   - transaction: the transaction
   - owner: who they belong to
   - items: the archives"
  [transaction
   owner
   items]
  (database/execute! transaction
                     ["INSERT INTO archives (owner_id, id, name, origin, month,
                         registered_on)
                       SELECT $1, * FROM unnest($2::uuid[], $3::text[],
                         $4::text[], $5::date[], $6::date[])"
                      owner
                      (mapv :id items)
                      (mapv :name items)
                      (mapv :origin items)
                      (mapv :month items)
                      (mapv :registered-on items)]))
