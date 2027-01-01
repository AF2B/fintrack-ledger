(ns fintrack.ledger.archive
  "Closed months and imported files, and how they compare over time.

   An archive is a map of :id, :name, :origin, :month, which only a closed month
   has, and :registered-on."
  (:require
   [fintrack.ledger.summary :as summary])
  (:import
   (java.time YearMonth)))

(set! *warn-on-reflection* true)

(def closed
  "The origin of the archive of a month that a person closed."
  "fechamento")

(def imported
  "The origin of the archive of a file that a person brought as history."
  "importacao")

(def origins
  "Every origin."
  #{closed imported})

(defn closing-name
  "Returns the name of the archive of a closed month. It is also the name of the
   file that a person exports, so that the same month is never archived twice.
   - month: the month"
  [month]
  (str month ".xlsx"))

;; A total is what the entries of an :archive-id that share :month, :category
;; and :direction add up to, in :amount-cents, and their :count. A tally is what
;; some totals add up to: the :totals, the :spending of each category and the
;; :count.

(def ^:private nothing
  {:totals summary/nothing :spending {} :count 0})

(defn- tally
  [tallied {:keys [direction category amount-cents] :as total}]
  (cond-> (-> tallied
              (update :totals summary/add total)
              (update :count + (:count total)))
    (= :expense direction) (update-in [:spending category]
                                      (fnil + 0)
                                      amount-cents)))

(defn- tally-by
  [key-of totals]
  (reduce (fn [found total]
            (update found (key-of total) (fnil tally nothing) total))
          (sorted-map)
          totals))

(defn- month-histories
  [totals]
  (let [tallies   (tally-by :month totals)
        summaries (map (comp summary/summary-of :totals) (vals tallies))]
    (mapv (fn [[month {:keys [spending]}] one accumulated]
            {:month             month
             :summary           one
             :spending          (summary/ranking spending)
             :accumulated-cents accumulated})
          tallies
          summaries
          (rest (reductions + 0 (map :balance-cents summaries))))))

(defn- year-of
  [{:keys [^YearMonth month]}]
  (.getYear month))

(defn- year-history
  "A year with fewer months does not compare with a whole one by the totals, but
   by what each month has. The averages are rounded down to the cent: an average
   never adds up to a total."
  [months]
  (let [size      (count months)
        totals    (apply merge-with
                         +
                         (map #(select-keys (:summary %)
                                            [:income-cents :expense-cents])
                              months))
        per-month #(quot % size)]
    {:year                  (year-of (first months))
     :month-count           size
     :summary               (summary/summary-of totals)
     :monthly-income-cents  (per-month (:income-cents totals))
     :monthly-expense-cents (per-month (:expense-cents totals))}))

(defn history
  "Returns everything that a person archived: each of the :archives with its
   :summary and its :count, each of the :months with what had accumulated until
   its end, each of the :years, and the :summary, the :spending and the :count
   of all of it.
   - archives: the archives, in the order to show
   - totals: the totals of these archives, in any order"
  [archives totals]
  (let [by-archive (group-by :archive-id totals)
        whole      (reduce tally nothing totals)
        months     (month-histories totals)]
    {:archives (mapv (fn [one]
                       (let [inside (reduce tally
                                            nothing
                                            (by-archive (:id one)))]
                         (assoc one
                                :summary (summary/summary-of (:totals inside))
                                :count (:count inside))))
                     archives)
     :months   months
     :years    (mapv year-history (partition-by year-of months))
     :summary  (summary/summary-of (:totals whole))
     :spending (summary/ranking (:spending whole))
     :count    (:count whole)}))
