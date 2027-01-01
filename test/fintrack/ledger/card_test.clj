(ns fintrack.ledger.card-test
  (:require
   [clojure.test :refer [deftest is]]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.sample :as sample]))

(defn- owing
  [amount]
  {:balance-cents (- amount) :scheduled-cents 0})

(deftest the-statements-around-today
  (let [charges [(sample/spent "last day" "outro" 100 "2026-04-24")
                 (sample/spent "closing day" "outro" 30 "2026-04-25")
                 (sample/earned "refund" "outro" 40 "2026-04-30")
                 (sample/spent "too old" "outro" 7 "2026-01-24")]
        found   (card/statements {:closing-day 25 :due-day 5}
                                 (sample/date "2026-04-25")
                                 (owing 130)
                                 (map card/charge-of charges))]
    (is (= 6 (count found)))
    (is (= [["2026-03-25" "2026-04-05" true 0 0 0]
            ["2026-04-25" "2026-05-05" true 1 100 100]
            ["2026-05-25" "2026-06-05" false 2 -10 0]]
           (map (juxt (comp str :closes-on)
                      (comp str :due-on)
                      :closed?
                      :count
                      :amount-cents
                      :remaining-cents)
                (take 3 found))))))

(deftest payments-cover-the-oldest-statement-first
  ;; Every payment that there can be: what is left adds up to what is owed.
  (let [oldest  11 ; from before the first statement
        older   30
        newer   50
        open    20
        later   7
        owed    (+ oldest older newer open)
        charges (map card/charge-of
                     [(sample/spent "older" "outro" older "2026-03-05")
                      (sample/spent "newer" "outro" newer "2026-04-05")
                      (sample/spent "open" "outro" open "2026-04-12")
                      (sample/spent "after today" "outro" later "2026-04-20")])]
    (doseq [paid      (range (inc owed))
            scheduled (range 0 (inc owed) 7)]
      (let [covered  (+ paid scheduled)
            position {:balance-cents   (- paid owed)
                      :scheduled-cents scheduled}

            [one two three] (card/statements {:closing-day 10 :due-day 17}
                                             (sample/date "2026-04-15")
                                             position
                                             charges)]
        (is (= [(max 0 (- oldest covered))
                0
                (max 0 (- (+ oldest older) covered))
                (max 0 (- (+ oldest older newer) covered))
                (max 0 (min older (- (+ oldest older) paid)))
                (max 0 (min (+ older newer) (- (+ oldest older newer) paid)))
                [(+ open later) 0 0]]
               [(:carried-cents one)
                (:carried-cents two)
                (+ (:remaining-cents one) (:carried-cents one))
                (+ (:remaining-cents one)
                   (:carried-cents one)
                   (:remaining-cents two))
                (+ (:remaining-cents one) (:scheduled-cents one))
                (+ (:remaining-cents one)
                   (:scheduled-cents one)
                   (:remaining-cents two)
                   (:scheduled-cents two))
                ((juxt :amount-cents :remaining-cents :scheduled-cents)
                 three)]))))))

(def ^:private open-place
  "Two closed statements come before the open one."
  2)

(defn- growing?
  [days]
  (every? (fn [[one other]] (calendar/before? one other))
          (partition 2 1 days)))

(defn- right?
  "Tells whether what was bought today is only in the open statement, and the
   dates are in order."
  [card day]
  (let [found        (card/statements card
                                      day
                                      (owing 1)
                                      [{:date day :amount-cents 1}])
        [start end]  (card/window card day)
        [early late] (card/window-of-any-card day)
        month        (calendar/month-of day)]
    (and (= (map #(if (= open-place %) 1 0) (range (count found)))
            (map :amount-cents found))
         (= (map #(< % open-place) (range (count found))) (map :closed? found))
         (every? #(not (calendar/before? (:due-on %) (:closes-on %))) found)
         (growing? (map :closes-on found))
         (growing? (map :due-on found))
         (calendar/after? (:closes-on (nth found open-place)) day)
         (not (neg? (compare start early)))
         (not (pos? (compare start month)))
         (not (pos? (compare month end)))
         (not (pos? (compare end late))))))

(deftest a-purchase-is-in-the-statement-that-closes-right-after-it
  ;; Every card that there can be, on days that cover a leap year.
  (let [days (sample/days-from (inc (* 4 365)) (sample/date "2027-01-01"))]
    (is (empty? (for [closing-day (range 1 32)
                      due-day     (range 1 32)
                      day         (take-nth 31 (drop due-day days))
                      :let        [card {:closing-day closing-day
                                         :due-day     due-day}]
                      :when       (not (right? card day))]
                  [card day])))))

(deftest every-entry-is-in-the-statement-that-counts-it
  (doseq [closing-day (range 1 32)]
    (let [card        {:closing-day closing-day :due-day 5}
          today       (sample/date "2026-03-15")
          [start end] (card/window card today)
          entries     (->> (sample/days-from 400 (calendar/first-day start))
                           (take-while #(not (calendar/after?
                                              %
                                              (calendar/last-day end))))
                           (map #(-> (sample/spent "x" "outro" 1 "2026-01-01")
                                     (assoc :date %))))]
      (doseq [{:keys [closes-on amount-cents] :as statement}
              (card/statements card
                               today
                               (owing 0)
                               (map card/charge-of entries))]
        (let [found (card/statement-entries card closes-on entries)]
          (is (= (:count statement) (:count found)))
          (is (= amount-cents (get-in found [:totals :expense-cents])))))
      (let [found (card/statement-entries card
                                          (sample/date "2026-03-01")
                                          entries)]
        (if (= 1 closing-day)
          (is (= 28 (:count found)))
          (is (= :not-found (sample/error-of found))))))))

(deftest the-days-of-a-card
  (is (= [] (card/failures {:closing-day 31 :due-day 1})))
  (is (= ["closing_day" "due_day"]
         (card/failures {:closing-day 0 :due-day 32}))))
