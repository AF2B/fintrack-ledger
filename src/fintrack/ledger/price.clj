(ns fintrack.ledger.price
  "How much what a person buys costs over time. A price is what a unit cost,
   :amount-cents, in a :store on a :date."
  (:require
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.words :as words]
   [fintrack.money :as money]))

(def compared-months
  "How many months back prices are compared."
  12)

(def ^:private max-products
  "How many products the answer has. The basket counts all of them."
  300)

(defn cost
  "Returns the price of a quantity. Half a cent rounds up.
   - quantity: how much is bought, in ten-thousandths of the unit
   - price: what a unit costs"
  [quantity price]
  (quot (+ (* (:amount-cents price) quantity)
           (quot coupon/quantity-scale 2))
        coupon/quantity-scale))

(defn change-between
  "Returns how much more the second amount is, in relation to the first, in
   basis points.
   - before: the amount before, which means 100%
   - now: the amount now"
  [before now]
  (if (zero? before)
    0
    (- (money/share now before) money/whole-share)))

(defn product-key
  "Returns what tells two products apart, whatever the store.
   - product: what has :description and :unit"
  [product]
  (let [{:keys [description unit]} product]
    [(words/name-key description) (words/name-key unit)]))

(defn- bought
  "Adds a purchase to the history of a product."
  [history
   price
   quantity]
  (let [same-day?  (= (:date price) (:date (:latest history)))
        store-key  (comp words/name-key :store)
        this-store (store-key price)]
    (assoc history
           :latest price
           :by-store (cons price
                           (remove #(= this-store (store-key %))
                                   (:by-store history)))
           :days (cond-> (:days history) (not same-day?) inc)
           :quantity-e4 (if same-day?
                          (min coupon/max-quantity
                               (+ (:quantity-e4 history) quantity))
                          quantity))))

(defn histories
  "Returns the history of every product that was bought: its :description, its
   :unit, the :first price and the :latest one, the latest one of each store in
   :by-store, from the newest to the oldest, on how many :days it was bought and
   what was bought on the last one, :quantity-e4.

   The code does not help to group the items, because each store has its own.
   What came for free has no price.
   - coupons: the purchases, in any order"
  [coupons]
  (->> (for [purchase (sort-by (juxt :date :access-key) coupons)
             item     (:items purchase)
             :when    (pos? (:unit-price-cents item))]
         [item {:amount-cents (:unit-price-cents item)
                :store        (:store purchase)
                :date         (:date purchase)}])
       (reduce (fn [known [{:keys [quantity-e4] :as item} price]]
                 (update known
                         (product-key item)
                         (fn [history]
                           (if history
                             (bought history price quantity-e4)
                             {:description (:description item)
                              :unit        (:unit item)
                              :first       price
                              :latest      price
                              :by-store    (list price)
                              :days        1
                              :quantity-e4 quantity-e4}))))
               {})
       vals))

(defn- cheapest-of
  "Among equal prices, the most recent one is the one to choose."
  [{:keys [latest by-store]}]
  (reduce (fn [best other]
            (if (< (:amount-cents other) (:amount-cents best)) other best))
          latest
          by-store))

(defn compare-prices
  "Follows the price of every product. The :basket is one purchase of everything
   that was bought on two days or more, in the quantities of the last time. The
   :products are the most bought ones, from the most frequent to the least.
   - coupons: the purchases, in any order"
  [coupons]
  (let [known    (histories coupons)
        repeated (filter #(> (:days %) 1) known)
        cost-at  (fn [moment]
                   (money/total (map #(cost (:quantity-e4 %) (moment %))
                                     repeated)))
        before   (cost-at :first)
        now      (cost-at :latest)]
    {:basket   {:count        (count repeated)
                :before-cents before
                :now-cents    now
                :change-bp    (change-between before now)}
     :products (->> known
                    (sort-by (juxt (comp - :days) :description :unit))
                    (take max-products)
                    (mapv (fn [{:keys [latest] :as history}]
                            (-> history
                                (select-keys [:description :unit :days :first
                                              :latest])
                                (assoc :cheapest (cheapest-of history)
                                       :change-bp
                                       (change-between
                                        (:amount-cents (:first history))
                                        (:amount-cents latest)))))))}))
