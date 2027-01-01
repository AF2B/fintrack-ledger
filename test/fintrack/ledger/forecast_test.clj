(ns fintrack.ledger.forecast-test
  (:require
   [clojure.test :refer [are deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.forecast :as forecast]
   [fintrack.ledger.recurring :as recurring]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.scenario :as scenario]
   [fintrack.ledger.simulation :as simulation]
   [fintrack.money :as money]))

(def ^:private today (sample/date "2026-04-10"))
(def ^:private current (calendar/month-of today))
(def ^:private rent (sample/repeating 1 "Aluguel" :expense 100 31))

;; Recurring entries

(deftest the-day-fits-short-months
  (are [month day] (= (sample/date day)
                      (:date (recurring/entry-in (sample/month month) rent)))
    "2026-02" "2026-02-28"
    "2026-04" "2026-04-30"))

(deftest what-every-month-has-at-least
  (is (= [600 200 400]
         ((juxt :income-cents :expense-cents :balance-cents)
          (recurring/summarize
           [rent rent (sample/repeating 3 "Salário" :income 600 5)])))))

(deftest upcoming-expenses-cross-the-month
  (let [known (sample/repeating 6 "already recorded" :expense 1 31)]
    (is (= [[(sample/date "2026-01-28") "today" false]
            [(sample/date "2026-01-31") "already recorded" true]
            [(sample/date "2026-02-04") "last of the window" false]]
           (->> (forecast/upcoming
                 (sample/date "2026-01-28")
                 [(assoc (recurring/entry-in (sample/month "2026-01") known)
                         :id (sample/id 0)
                         :note "changed")]
                 [(sample/repeating 1 "last of the window" :expense 1 4)
                  (sample/repeating 2 "after it" :expense 1 5)
                  (sample/repeating 3 "today" :expense 1 28)
                  (sample/repeating 4 "yesterday" :expense 1 27)
                  (sample/repeating 5 "income" :income 1 30)
                  known]
                 [])
                (map (juxt :date :description :recorded?)))))))

(defn- first-expense
  "Returns what the first month spends with these recurring entries, when the
   first of them was already recorded."
  [recorded repeating]
  (-> (forecast/forecast 0
                         current
                         [(sample/recorded
                           (recurring/entry-in current recorded))]
                         repeating)
      (get-in [:months 0 :summary :expense-cents])))

(deftest a-recorded-entry-counts-once
  (let [of-bank #(assoc rent :account (sample/id %))]
    (is (= 100 (first-expense rent [(of-bank 9)]))
        "whatever its account")
    (is (= 200 (first-expense (of-bank 8) [(of-bank 8) (of-bank 9)]))
        "the same fee of two banks is two entries")))

;; Scenarios

(def ^:private salary (sample/id 50))
(def ^:private course (sample/id 60))

(def ^:private nobody
  {:starting-cents 0
   :entries        []
   :recurring      []
   :living         {}
   :accounts       []
   :card-entries   []})

(def ^:private household
  "Has a salary of 500, and three installments of 10 left to pay, the first in
   this month."
  (assoc nobody
         :starting-cents 1000
         :entries (for [number [1 2 3]]
                    (assoc (sample/recorded
                            (sample/spent "Curso" "outro" 10 "2026-04-10")
                            number)
                           :date (calendar/add-months-to-date today
                                                              (dec number))
                           :installment {:plan-id course
                                         :number  number
                                         :count   3}))
         :recurring [(sample/repeating 50 "Salário" :income 500 31)]
         :living {(sample/month "2026-03") 100}))

(defn- checked
  "Returns the scenario that a client sends, or the failure."
  [sent]
  (scenario/check today (sample/sent scenario/draft sent)))

(defn- simulated
  [known sent]
  (simulation/simulate today known (checked sent)))

(defn- differences-of
  "Returns what each month has more or less than before."
  [known sent]
  (let [{:keys [changed] :as found} (simulated known sent)

        balances #(map (comp :balance-cents :summary) (:months %))]
    (map - (balances changed) (balances (:current found)))))

(def ^:private raise {:id salary :amount-cents 600 :from "2026-05"})
(def ^:private settlement {:plan-id course :amount-cents 15})

(deftest what-a-scenario-changes
  (are [changes wanted]
       (= wanted (differences-of household (assoc changes :months 4)))
    {}
    [0 0 0 0]

    {:purchases [{:amount-cents 100 :installments 1 :date "2026-05-03"}]}
    [0 -100 0 0]

    {:purchases [{:amount-cents 100 :installments 3 :date today}]}
    [-33 -33 -34 0]

    {:monthly [{:direction    "saida"
                :amount-cents 50
                :from         "2026-05"
                :until        "2026-06"}]}
    [0 -50 -50 0]

    {:monthly [{:direction "entrada" :amount-cents 50 :from "2026-06"}]}
    [0 0 50 50]

    {:recurring [raise]}
    [0 100 100 100]

    ;; A raise, and then no salary.
    {:recurring [{:id salary :from "2026-06"} raise]}
    [0 100 -500 -500]

    {:settlements [settlement]}
    [-15 10 10 0]))

(deftest a-settled-sale-is-money-that-comes-in
  (is (= [15]
         (differences-of (update household
                                 :entries
                                 (partial map #(assoc % :direction :income)))
                         {:months 1 :settlements [settlement]}))))

(deftest a-simulation-tells-when-the-money-ends
  (let [found (simulated (assoc nobody :starting-cents 250)
                         {:months  4
                          :monthly [{:direction    "saida"
                                     :amount-cents 100
                                     :from         "2026-04"}]})
        told  (juxt :negative-month :lowest-cents :average-cents)]
    (is (= [nil 250 0] (told (:current found))))
    (is (= [(sample/month "2026-06") -150 -100] (told (:changed found))))))

(deftest what-was-already-spent-is-not-spent-again
  (let [known    (assoc nobody
                        :living {(sample/month "2026-02") 100
                                 (sample/month "2026-03") 301
                                 current                  50})
        expenses #(map (comp :expense-cents :summary)
                       (get-in % [:current :months]))
        usual    (simulation/simulate today known (scenario/unchanged 2))
        chosen   (simulation/simulate today
                                      known
                                      (assoc (scenario/unchanged 2)
                                             :living-cents 30))]
    (is (= 200 (:living-cents usual)))
    (is (= [150 200] (expenses usual)))
    (is (= [0 30] (expenses chosen)))))

(deftest a-purchase-on-a-card-makes-its-statements-larger
  (let [card  (sample/id 7)
        known (assoc nobody
                     :accounts [(assoc (sample/account 7 "Cartão" false)
                                       :card {:closing-day 25 :due-day 5}
                                       :balance-cents 0
                                       :scheduled-cents 0)]
                     :card-entries [(entry/in-account
                                     (sample/recorded
                                      (sample/spent "Livro"
                                                    "outro"
                                                    70
                                                    "2026-04-10"))
                                     card)])]
    (is (= [{:account       card
             :name          "Cartão"
             :due-on        (sample/date "2026-05-05")
             :current-cents 70
             :changed-cents 120}
            {:account       card
             :name          "Cartão"
             :due-on        (sample/date "2026-06-05")
             :current-cents 0
             :changed-cents 50}]
           (:cards (simulated known
                              {:months    1
                               :purchases [{:amount-cents 100
                                            :installments 2
                                            :date         today
                                            :account      card}
                                           {:amount-cents 900
                                            :installments 1
                                            :date         today}]}))))))

(deftest a-scenario-refers-to-what-exists
  (are [changes place]
       (= [place]
          (sample/fields-of (simulated household (assoc changes :months 1))))
    {:purchases [{:amount-cents 1
                  :installments 1
                  :date         today
                  :account      (sample/id 99)}]}
    "purchases[0]"

    {:recurring [{:id (sample/id 99) :from "2026-04"}]}
    "recurring[0]"

    {:settlements [{:plan-id (sample/id 99) :amount-cents 1}]}
    "settlements[0]"))

(deftest an-invalid-scenario-names-every-problem
  (is (= ["months"
          "living_cents"
          "purchases[1]"
          "purchases[2]"
          "monthly[0]"
          "monthly[1]"
          "recurring[0]"
          "settlements[0]"]
         (sample/fields-of
          (checked
           {:months       25
            :living-cents -1
            :purchases    [{:amount-cents 1 :installments 1 :date today}
                           {:amount-cents 1 :installments 2 :date today}
                           {:amount-cents 1
                            :installments 1
                            :date         "2026-03-31"}]
            :monthly      [{:amount-cents 1 :from "2026-04"}
                           {:direction    "entrada"
                            :amount-cents 1
                            :from         "2026-04"
                            :until        "2026-03"}]
            :recurring    [{:amount-cents 1}]
            :settlements  [{}]})))))

(deftest a-simulation-starts-from-the-forecast
  (let [unchanged (scenario/unchanged forecast/forecast-months)
        found     (simulation/simulate today
                                       household
                                       (assoc unchanged :living-cents 0))]
    (is (= (forecast/forecast (:starting-cents household)
                              current
                              (:entries household)
                              (:recurring household))
           (select-keys (:current found) [:starting-cents :months])))
    (testing "without a change, both sides are the same"
      (is (= (:current found) (:changed found))))))

(check/defspec a-purchase-costs-its-price sample/tries
  ;; No installment is lost, and the rest of the balance does not move.
  (prop/for-all
   [price (gen/choose 24 1000000000)
    installments (gen/choose 1 20)
    day (gen/elements (sample/days-from 60 today))]
    (= (- price)
       (money/total
        (differences-of household
                        {:months    24
                         :purchases [{:amount-cents price
                                      :installments installments
                                      :date         day}]})))))
