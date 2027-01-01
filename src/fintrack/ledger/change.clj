(ns fintrack.ledger.change
  "How the expenses of a month changed since the month before."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.summary :as summary]
   [fintrack.money :as money]))

(defn- change
  "Returns a total beside the one of the month before. The difference is
   negative when it got smaller."
  [total previous]
  {:total-cents      total
   :previous-cents   previous
   :difference-cents (- total previous)})

(defn- spending-until
  [last-day entries]
  (summary/spending-of (remove #(calendar/after? (:date %) last-day) entries)))

(defn compare-months
  "Compares two months. In the month that is still going on, both count only
   until today: a part of a month always looks cheaper than a whole one. The
   :categories are the ones whose total changed, from the largest change to the
   smallest.
   - today: today
   - month: the month to compare with the one before
   - current: its entries
   - before: the entries of the month before"
  [today
   month
   current
   before]
  (let [previous  (calendar/add-months month -1)
        ;; On its last day the month is whole, even when the one before was
        ;; longer.
        going-on? (and (= month (calendar/month-of today))
                       (not= today (calendar/last-day month)))
        now       (spending-until (if going-on?
                                    today
                                    (calendar/last-day month))
                                  current)
        then      (spending-until (if going-on?
                                    (calendar/add-months-to-date today -1)
                                    (calendar/last-day previous))
                                  before)]
    {:previous-month previous
     :until          (when going-on? today)
     :expense        (change (money/total (vals now)) (money/total (vals then)))
     :categories     (->> (keys (merge now then))
                          (map #(assoc (change (now % 0) (then % 0))
                                       :category %))
                          (remove (comp zero? :difference-cents))
                          (sort-by (juxt (comp - abs :difference-cents)
                                         :category))
                          vec)}))
