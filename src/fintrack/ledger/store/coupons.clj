(ns fintrack.ledger.store.coupons
  "Keeps the fiscal coupons: what was bought with each entry, which the coupon
   names in :transaction-id."
  (:require
   [borba.railway :as railway]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(def ^:private max-similar
  "More than a person can tell apart."
  5)

(defn- coupon-of
  "Puts together the lines of a coupon, one for each item."
  [[{:keys [transaction-id access-key store bought-on paid-cents]} :as lines]]
  {:transaction-id transaction-id
   :access-key     access-key
   :store          store
   :date           bought-on
   :total-cents    paid-cents
   :items          (mapv #(select-keys %
                                       [:description :code :quantity-e4 :unit
                                        :unit-price-cents :total-cents])
                         lines)})

(defn- select
  "Returns coupons, without the one of an entry that was just deleted.
   - transaction: the transaction
   - owner: who they belong to, which becomes $1
   - condition: another condition, which starts with AND
   - values: the values from $2 on"
  [transaction
   owner
   condition
   &
   values]
  (->> (database/rows
        transaction
        (into [(str "SELECT transaction_id, access_key, store, bought_on,
                       coupons.total_cents AS paid_cents, description, code,
                       quantity_e4, unit, unit_price_cents,
                       coupon_items.total_cents
                     FROM coupons
                     JOIN coupon_items USING (owner_id, transaction_id)
                     WHERE owner_id = $1 AND transaction_id IN (
                       SELECT id FROM transactions WHERE owner_id = $1
                     ) " condition "
                     ORDER BY transaction_id, position")
               owner]
              values))
       (partition-by :transaction-id)
       (mapv coupon-of)))

(defn of-entry
  "Returns what was bought with an entry, or nil when it has no coupon.
   - database: the database
   - owner: who the entry belongs to
   - entry-id: the identifier of the entry"
  [database
   owner
   entry-id]
  (some-> (database/reading database
                            #(select %
                                     owner
                                     "AND transaction_id = $2"
                                     entry-id))
          first
          (dissoc :transaction-id)))

(defn since
  "Returns every purchase from a day on.
   - database: the database
   - owner: who they belong to
   - start: the day"
  [database
   owner
   start]
  (database/reading database #(select % owner "AND bought_on >= $2" start)))

(defn match
  "Returns the entries that a purchase may already be: the :recorded one, which
   has its coupon, or nil, and the :similar ones, which have its amount and
   about its day.
   - database: the database
   - owner: who they belong to
   - purchase: a map of the :key of the coupon, the :total-cents that was paid
     and the :date"
  [database
   owner
   purchase]
  (database/reading
   database
   (fn [transaction]
     {:recorded (first (line/select transaction
                                    owner
                                    "AND id IN (
                                       SELECT transaction_id FROM coupons
                                       WHERE owner_id = $1 AND access_key = $2
                                     )"
                                    (:key purchase)))
      :similar  (line/select transaction
                             owner
                             "AND amount_cents = $2 AND direction = $3
                                AND archive_id IS NULL
                                AND occurred_on BETWEEN $4::date - $5::integer
                                  AND $4::date + $5::integer
                                AND id NOT IN (
                                  SELECT transaction_id FROM coupons
                                  WHERE owner_id = $1
                                )
                              ORDER BY abs(occurred_on - $4::date), id
                              LIMIT $6"
                             (:total-cents purchase)
                             :expense
                             (:date purchase)
                             coupon/match-days
                             max-similar)})))

(defn insert-all!
  "Records coupons as they are.
   - transaction: the transaction
   - owner: who they belong to
   - coupons: the coupons"
  [transaction
   owner
   coupons]
  (let [items (for [{:keys [transaction-id] :as one} coupons

                    [position item] (map-indexed vector (:items one))]
                (assoc item :transaction-id transaction-id :position position))]
    (database/execute! transaction
                       ["INSERT INTO coupons (owner_id, transaction_id,
                           access_key, store, bought_on, total_cents)
                         SELECT $1, * FROM unnest($2::uuid[], $3::text[],
                           $4::text[], $5::date[], $6::bigint[])"
                        owner
                        (mapv :transaction-id coupons)
                        (mapv :access-key coupons)
                        (mapv :store coupons)
                        (mapv :date coupons)
                        (mapv :total-cents coupons)])
    (database/execute! transaction
                       ["INSERT INTO coupon_items (owner_id, transaction_id,
                           position, description, code, quantity_e4, unit,
                           unit_price_cents, total_cents)
                         SELECT $1, * FROM unnest($2::uuid[], $3::bigint[],
                           $4::text[], $5::text[], $6::bigint[], $7::text[],
                           $8::bigint[], $9::bigint[])"
                        owner
                        (mapv :transaction-id items)
                        (mapv :position items)
                        (mapv :description items)
                        (mapv :code items)
                        (mapv :quantity-e4 items)
                        (mapv :unit items)
                        (mapv :unit-price-cents items)
                        (mapv :total-cents items)])))

(defn save!
  "Records what was bought with an entry, in the place of any other coupon.
   Another entry may already have it.
   - database: the database
   - owner: who the entry belongs to
   - one: the coupon, with the :transaction-id of the entry"
  [database
   owner
   one]
  (let [{:keys [transaction-id access-key]} one]
    (change/change!
     database
     owner
     (fn [transaction]
       (result/attempt
        [_ (change/check-editable transaction owner [transaction-id])]
         ;; A coupon whose entry was just deleted is free again.
         (database/execute! transaction
                            ["DELETE FROM coupons
                              WHERE owner_id = $1 AND (
                                transaction_id = $2
                                OR (access_key = $3 AND transaction_id NOT IN (
                                  SELECT id FROM transactions WHERE owner_id =
                                  $1
                                ))
                              )"
                             owner
                             transaction-id
                             access-key])
         (database/when-unique (railway/failure :duplicate)
                               #(insert-all! transaction owner [one])))))))

(defn delete!
  "Removes the coupon of an entry, if there is one.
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
                          ["DELETE FROM coupons
                            WHERE owner_id = $1 AND transaction_id = $2"
                           owner
                           entry-id])))))

(defn select-all
  "Returns every coupon.
   - transaction: the transaction
   - owner: who they belong to"
  [transaction owner]
  (select transaction owner ""))
