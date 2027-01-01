(ns fintrack.ledger.shopping
  "Where a shopping list costs less, by what the person paid in each store.

   A list has the :items to buy, each one with :description, :unit and
   :quantity-e4, and what each trip costs, :trip-cost-cents."
  (:require
   [fintrack.ledger.check :as check]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.price :as price]
   [fintrack.ledger.words :as words]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]
   [fintrack.text :as text]))

(def ^:private max-items
  "A large purchase of a family for the month."
  100)

(def max-stores
  "How many stores are combined two by two. The ones that have more items of the
   list are chosen: more stores than this would make the answer slow, and nobody
   visits them."
  40)

(def draft
  "Reads a shopping list."
  (fields/object
   {:items           (fields/default
                      (fields/many
                       (fields/object
                        {:description (fields/default fields/text "")
                         :unit        (fields/default fields/text "")
                         :quantity-e4 (fields/default fields/integer 0)}))
                      [])
    :trip-cost-cents (fields/default fields/integer 0)}))

(defn- item?
  [{:keys [description unit quantity-e4]}]
  (and (check/text? check/max-description (text/strip description))
       (check/optional-text? check/max-description unit)
       (< 0 quantity-e4 (inc coupon/max-quantity))))

(defn check
  "Returns a list, or the failure with the names of the invalid fields and
   items, such as items[2].
   - written: what `draft` reads"
  [written]
  (let [{:keys [items trip-cost-cents]} written]
    (check/accept
     (concat [["items" (<= 1 (count items) max-items)]
              ["trip_cost_cents" (<= 0 trip-cost-cents money/max-amount)]]
             (check/place-rules "items" item? items))
     written)))

;; An offer is a :wanted item and the latest price of it in each store, :prices,
;; by the plain name of the store.

(defn- prices-by-product
  [coupons]
  (into {}
        (map (fn [{:keys [by-store] :as history}]
               [(price/product-key history)
                (into {} (map (juxt (comp words/name-key :store) identity))
                      by-store)]))
        (price/histories coupons)))

(defn- stores-of
  "Returns the stores that sell something of the list, from the one that has the
   most items."
  [offers]
  (->> (mapcat (comp keys :prices) offers)
       frequencies
       (sort-by (fn [[store places]] [(- places) store]))
       (map first)))

(defn- cheapest
  "Among equal prices, the most recent one is the one to trust."
  [prices]
  (first (sort (fn [one other]
                 (compare [(:amount-cents one) (:date other) (:store one)]
                          [(:amount-cents other) (:date one) (:store other)]))
               prices)))

(defn- plan-at
  "Buys each item where it costs less among some stores.
   - trip-cost: what each trip costs
   - offers: what can be bought
   - chosen: the plain names of the stores"
  [trip-cost
   offers
   chosen]
  (let [here   (for [{:keys [wanted prices]} offers]
                 [wanted (cheapest (keep prices chosen))])
        bought (for [[wanted best] here
                     :when best]
                 (assoc wanted
                        :price best
                        :cost-cents (price/cost (:quantity-e4 wanted) best)))
        stores (->> bought
                    (map (comp :store :price))
                    (into (sorted-map) (map (juxt words/name-key identity)))
                    vals
                    vec)
        goods  (money/total (map :cost-cents bought))
        trips  (* trip-cost (count stores))]
    {:stores      stores
     :lines       (vec bought)
     :missing     (into [] (comp (remove second) (map first)) here)
     :goods-cents goods
     :trips-cents trips
     :total-cents (+ goods trips)}))

(defn- rank
  "Returns what makes a plan better than another one, the smallest first."
  [{:keys [missing total-cents stores]}]
  ;; Two vectors of different sizes compare by their sizes first, as the number
  ;; of stores asks.
  [(count missing) total-cents stores])

(defn- best-of
  [plans]
  (first (sort-by rank plans)))

(defn plan
  "Compares every store, and every two of them. Leaving fewer items out comes
   first, and then the cost, which includes one trip for each store.

   Returns the :plans, the best one first: it may take one store or two, and the
   other one, when there is one, is the best with a single store. What has no
   known price anywhere is in :unknown. Each plan has its :stores, its :lines,
   which are items with the :price and the :cost-cents, and the :missing items,
   which these stores were never seen selling, although another one was.
   - wanted: the list
   - coupons: the purchases, in any order"
  [wanted coupons]
  (let [{:keys [items trip-cost-cents]} wanted

        known      (prices-by-product coupons)
        everything (map (fn [item]
                          {:wanted item
                           :prices (known (price/product-key item))})
                        items)
        offered    (filterv (comp seq :prices) everything)
        candidates (vec (take max-stores (stores-of offered)))
        plan-for   #(plan-at trip-cost-cents offered %)
        single     (best-of (map (comp plan-for vector) candidates))
        ;; Two stores that are not both needed are one store with a useless
        ;; trip.
        pair       (best-of (for [place (range (count candidates))
                                  other (subvec candidates (inc place))
                                  :let  [both (plan-for [(candidates place)
                                                         other])]
                                  :when (< 1 (count (:stores both)))]
                              both))]
    {:plans   (cond
                (nil? single)
                []

                (and pair (neg? (compare (rank pair) (rank single))))
                [pair single]

                :else
                [single])
     :unknown (into [] (comp (remove (comp seq :prices)) (map :wanted))
                    everything)}))
