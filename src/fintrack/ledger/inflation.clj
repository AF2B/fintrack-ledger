(ns fintrack.ledger.inflation
  "How much more a person pays for what they buy again and again, beside the
   official index."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.price :as price]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]))

(def needed-products
  "Fewer products than this would tell about them, and not about the life of a
   person."
  5)

(def needed-days
  "Closer purchases tell the price of a store or of a day, and not a change over
   time."
  28)

(def ^:private max-products
  "Far more than a person reads. The basket counts all of them."
  100)

(def ^:private max-months 60)

(def ^:private wild-change
  "Prices that double in a month, or that cost nothing, in basis points."
  10000)

(def draft
  "Reads the official index: how much prices changed in each month."
  (fields/object
   {:index (fields/default (fields/many
                            (fields/object
                             {:month     (fields/required fields/month)
                              :change-bp (fields/required fields/integer)}))
                           [])}))

(defn check
  "Returns the official change of each month, in basis points, or the failure.
   An empty index is accepted: the person still sees their own prices.
   - written: what `draft` reads"
  [written]
  (let [{:keys [index]} written]
    (check/accept
     [["index" (and (<= (count index) max-months)
                    (every? #(<= (- wild-change) (:change-bp %) wild-change)
                            index))]]
     (into {} (map (juxt :month :change-bp)) index))))

(defn- change-of
  "Returns a product at its first and at its latest price, in the quantity of
   the last time."
  [{:keys [latest quantity-e4] :as history}]
  (let [before (price/cost quantity-e4 (:first history))
        now    (price/cost quantity-e4 latest)]
    (-> history
        (select-keys [:description :unit :first :latest])
        (assoc :before-cents before
               :now-cents now
               :increase-cents (- now before)
               :change-bp (price/change-between (:amount-cents (:first history))
                                                (:amount-cents latest))))))

(defn- months-after
  "The index of a month is the change since the month before it, so the month of
   the first price is out."
  [start end]
  (calendar/months-from (calendar/add-months start 1)
                        (max 0 (calendar/months-between start end))))

(defn- earliest
  [one other]
  (if (calendar/before? one other) one other))

(defn- factor
  [change-bp]
  (+ 1 (/ change-bp money/whole-share)))

(defn- official-cost
  "Returns what the basket would cost now if its prices had followed the
   official index, and the last month that counts, or nil when the index does
   not cover the comparison. Each product follows the index between its own two
   purchases. Only the total is rounded."
  [index changes]
  (when (seq index)
    (let [months     (sort (keys index))
          last-month (last months)
          month-of   (comp calendar/month-of :date)
          ;; The index of the last months comes out later: until then, they
          ;; count as no change.
          until      #(earliest last-month (month-of (:latest %)))
          factors    (fn [change]
                       (map index
                            (months-after (month-of (:first change))
                                          (until change))))]
      (when (every? #(every? some? (factors %)) changes)
        (let [exact  (transduce (map #(reduce *
                                              (:before-cents %)
                                              (map factor (factors %))))
                                +
                                changes)
              amount (long (bigint (+ exact 1/2)))]
          {:amount-cents amount
           :change-bp    (price/change-between
                          (money/total (map :before-cents changes))
                          amount)
           :until        (last (sort (cons (first months)
                                           (map until changes))))})))))

(defn measure
  "Compares the prices of everything that was bought again after some time.
   There is no :basket while the products are too few to mean anything. The
   :products go from the one that weighs the most on it to the one that helps
   the most.
   - index: the official change of each month
   - coupons: the purchases, in any order"
  [index coupons]
  (let [changes (->> (price/histories coupons)
                     (filter #(>= (calendar/days-between
                                   (:date (:first %))
                                   (:date (:latest %)))
                                  needed-days))
                     (map change-of))
        enough? (>= (count changes) needed-products)
        before  (money/total (map :before-cents changes))
        now     (money/total (map :now-cents changes))]
    {:count       (count changes)
     :needed      needed-products
     :needed-days needed-days
     :basket      (when enough?
                    {:before-cents before
                     :now-cents    now
                     :change-bp    (price/change-between before now)
                     :official     (official-cost index changes)})
     :products    (if enough?
                    (->> changes
                         (sort-by (juxt (comp - :increase-cents)
                                        :description
                                        :unit))
                         (into []
                               (comp (take max-products)
                                     (map #(dissoc %
                                                   :before-cents
                                                   :now-cents)))))
                    [])}))
