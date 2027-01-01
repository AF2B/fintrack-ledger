(ns fintrack.ledger.summary
  "Totals of what comes in and goes out."
  (:require
   [fintrack.money :as money]))

(def nothing
  "The totals of nothing."
  {:income-cents 0 :expense-cents 0})

(defn add
  "Adds an entry, or anything with a direction and an amount, to totals.
   - totals: the totals until now
   - entry: what has :direction and :amount-cents"
  [totals entry]
  (let [{:keys [direction amount-cents]} entry]
    (case direction
      :income  (update totals :income-cents + amount-cents)
      :expense (update totals :expense-cents + amount-cents))))

(defn totals-of
  "Adds up entries.
   - entries: the entries"
  [entries]
  (reduce add nothing entries))

(defn summary-of
  "Returns totals with what derives from them: the balance, and how much of the
   income was spent.
   - totals: the totals"
  [totals]
  (let [{:keys [income-cents expense-cents]} totals]
    (assoc totals
           :balance-cents (- income-cents expense-cents)
           :spending-rate-bp (money/share expense-cents income-cents))))

(defn summarize
  "Returns the summary of entries.
   - entries: the entries"
  [entries]
  (summary-of (totals-of entries)))

(defn spending-of
  "Returns how much was spent in each category.
   - entries: the entries"
  [entries]
  (reduce (fn [spending {:keys [direction category amount-cents]}]
            (if (= :expense direction)
              (update spending category (fnil + 0) amount-cents)
              spending))
          {}
          entries))

(defn ranking
  "Returns the categories from the largest total to the smallest, each one with
   its share of the whole.
   - spending: how much was spent in each category"
  [spending]
  (let [whole (money/total (vals spending))]
    (->> spending
         (sort-by (fn [[category total]] [(- total) category]))
         (mapv (fn [[category total]]
                 {:category    category
                  :total-cents total
                  :share-bp    (money/share total whole)})))))
