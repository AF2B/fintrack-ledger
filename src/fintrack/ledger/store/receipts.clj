(ns fintrack.ledger.store.receipts
  "Keeps the files that prove the entries. A file is a map of :transaction-id
   and :content."
  (:require
   [borba.railway :as railway]
   [fintrack.ledger.receipt :as receipt]
   [fintrack.ledger.store.change :as change]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(set! *warn-on-reflection* true)

(defn content
  "Returns the file that proves an entry, or nil when it has none.
   - database: the database
   - owner: who the entry belongs to
   - entry-id: the identifier of the entry"
  [database
   owner
   entry-id]
  (database/reading database
                    #(database/value %
                                     ["SELECT content FROM receipts
                                       WHERE owner_id = $1
                                         AND transaction_id = $2"
                                      owner
                                      entry-id])))

(defn save!
  "Records the file that proves an entry, in the place of any other.
   - database: the database
   - owner: who the entry belongs to
   - entry-id: the identifier of the entry
   - file: the bytes of the file"
  [database
   owner
   entry-id
   ^bytes file]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [_      (change/check-editable transaction owner [entry-id])
       others (database/value transaction
                              ["SELECT
                                  coalesce(sum(octet_length(content)),
                                  0)::bigint
                                    AS size
                                FROM receipts
                                WHERE owner_id = $1 AND transaction_id <> $2"
                               owner
                               entry-id])]
       (if (> (+ others (alength file)) receipt/max-bytes-of-owner)
         (railway/failure :receipts-full)
         (database/execute! transaction
                            ["INSERT INTO receipts (owner_id, transaction_id,
                                content)
                              VALUES ($1, $2, $3)
                              ON CONFLICT (owner_id, transaction_id)
                              DO UPDATE SET content = excluded.content"
                             owner
                             entry-id
                             file]))))))

(defn delete!
  "Removes the file that proves an entry, if there is one.
   - database: the database
   - owner: who the entry belongs to
   - entry-id: the identifier of the entry"
  [database
   owner
   entry-id]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt [_ (change/check-editable transaction owner [entry-id])]
       (database/execute! transaction
                          ["DELETE FROM receipts
                            WHERE owner_id = $1 AND transaction_id = $2"
                           owner
                           entry-id])))))

(defn select-all
  "Returns every file, without the one of an entry that was just deleted.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (database/rows transaction
                 ["SELECT transaction_id, content FROM receipts
                   WHERE owner_id = $1 AND transaction_id IN (
                     SELECT id FROM transactions WHERE owner_id = $1
                   )
                   ORDER BY transaction_id"
                  owner]))

(defn insert-all!
  "Records files as they are.
   - transaction: the transaction
   - owner: who they belong to
   - items: the files"
  [transaction
   owner
   items]
  (database/execute! transaction
                     ["INSERT INTO receipts (owner_id, transaction_id, content)
                       SELECT $1, * FROM unnest($2::uuid[], $3::bytea[])"
                      owner
                      (mapv :transaction-id items)
                      (mapv :content items)]))
