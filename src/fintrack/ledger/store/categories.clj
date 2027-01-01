(ns fintrack.ledger.store.categories
  "Keeps the categories that a person creates."
  (:require
   [borba.railway :as railway]
   [fintrack.category :as category]
   [fintrack.ledger.store.change :as change]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(defn- own
  [{:keys [id label icon removed]}]
  {:id       (category/custom id)
   :label    label
   :icon     icon
   :income   false
   :removed? removed})

(defn select-all
  "Returns every category that the owner created, by name.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (mapv own
        (database/rows transaction
                       ["SELECT id, label, icon, removed FROM categories
                         WHERE owner_id = $1
                         ORDER BY lower(label), id"
                        owner])))

(defn categories
  "Returns the categories that the owner created, by name, the removed ones
   included.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database #(select-all % owner)))

(defn create!
  "Records a category and returns it.
   - database: the database
   - owner: who it belongs to
   - written: a map of :label and :icon"
  [database
   owner
   written]
  (let [{:keys [label icon]} written]
    (change/change!
     database
     owner
     (fn [transaction]
       (result/attempt
        [id (database/when-unique
             (railway/failure :duplicate)
             #(database/value transaction
                              ["INSERT INTO categories (owner_id, label, icon)
                                VALUES ($1, $2, $3)
                                RETURNING id"
                               owner
                               label
                               icon]))]
         (own {:id id :label label :icon icon :removed false}))))))

(defn remove!
  "Takes a category out of use, and keeps its name for the entries that have it.
   - database: the database
   - owner: who it belongs to
   - id: the identifier of the category"
  [database
   owner
   id]
  (change/change! database
                  owner
                  #(change/change-one! %
                                       ["UPDATE categories SET removed = true
                                         WHERE owner_id = $1 AND id = $2
                                           AND NOT removed"
                                        owner
                                        id])))

(defn insert-all!
  "Records categories as they are.
   - transaction: the transaction
   - owner: who they belong to
   - items: the categories"
  [transaction
   owner
   items]
  (database/execute! transaction
                     ["INSERT INTO categories (owner_id, id, label, icon,
                         removed)
                       SELECT $1, * FROM unnest($2::uuid[], $3::text[],
                         $4::text[], $5::boolean[])"
                      owner
                      (mapv (comp category/custom-id :id) items)
                      (mapv :label items)
                      (mapv :icon items)
                      (mapv :removed? items)]))
