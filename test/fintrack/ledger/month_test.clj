(ns fintrack.ledger.month-test
  (:require
   [clojure.test :refer [are deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar]
   [fintrack.category :as category]
   [fintrack.ledger.archive :as archive]
   [fintrack.ledger.change :as change]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.summary :as summary]
   [fintrack.money :as money]))

(def ^:private april (sample/month "2026-04"))

(defn- view
  ([entries]
   (view month/everything entries))
  ([wanted entries]
   (month/view april wanted (map sample/recorded entries))))

(defn- summary-in
  [income expense rate]
  {:income-cents     income
   :expense-cents    expense
   :balance-cents    (- income expense)
   :spending-rate-bp rate})

(deftest totals-spending-and-balance-of-a-month
  (let [seen (view [(sample/earned "Salário" "outro" 100000 "2026-04-05")
                    (sample/spent "Mercado" "alimentacao" 30000 "2026-04-05")
                    (sample/spent "Padaria" "alimentacao" 10000 "2026-04-10")
                    (sample/spent "Uber" "transporte" 10000 "2026-04-20")])]
    (is (= 4 (:count seen) (count (:transactions seen))))
    (is (false? (:closed? seen)))
    (is (= (summary-in 100000 50000 5000) (:summary seen)))
    (is (= [{:category "alimentacao" :total-cents 40000 :share-bp 8000}
            {:category "transporte" :total-cents 10000 :share-bp 2000}]
           (:spending seen)))
    (is (= [{:date (sample/date "2026-04-05") :balance-cents 70000}
            {:date (sample/date "2026-04-10") :balance-cents 60000}
            {:date (sample/date "2026-04-20") :balance-cents 50000}]
           (:balance seen)))))

(deftest a-filter-lists-without-changing-the-totals
  (let [entries [(sample/earned "Salário" "outro" 100000 "2026-04-05")
                 (assoc (sample/spent "Mercado" "mercado" 30000 "2026-04-10")
                        :account (sample/id 7))
                 (sample/spent "Uber" "transporte" 10000 "2026-04-20")]]
    (are [wanted names] (let [seen (view wanted entries)]
                          (and (= names (map :description (:transactions seen)))
                               (= 3 (:count seen))
                               (= 60000
                                  (get-in seen [:summary :balance-cents]))))
      {:text " MERC "}                ["Mercado"]
      {:category "transporte"}        ["Uber"]
      {:direction :income}            ["Salário"]
      {:from (sample/date "2026-04-10")
       :to   (sample/date "2026-04-20")}     ["Mercado" "Uber"]
      {:account (sample/id 7)}        ["Mercado"]
      {:account :none}                ["Salário" "Uber"]
      {:text "x"}                     [])))

(deftest a-search-forgives-accents-and-reads-the-note
  (let [entries [(sample/spent "Farmácia São João" "saude" 1 "2026-04-01")
                 (assoc (sample/spent "Padaria" "mercado" 1 "2026-04-01")
                        :note "Presente da Mãe")]]
    (are [text found] (= found (count (:transactions (view {:text text}
                                                           entries))))
      "farmacia"   1
      "FARMÁCIA"   1
      "sao joao"   1
      "Sa\u0303o"  1
      "padária"    1
      "mae"        1
      "a"          2
      ""           2
      "mercado"    0)))

(deftest tags-add-up
  (let [seen (view {:tag "FERIAS"}
                   [(assoc (sample/spent "Hotel" "viagem" 50000 "2026-04-05")
                           :note "#Férias")
                    (assoc (sample/earned "Estorno" "outro" 10000 "2026-04-06")
                           :note "#ferias #trabalho")
                    (assoc (sample/spent "Tinta" "moradia" 7000 "2026-04-07")
                           :note "#casa")
                    (sample/spent "Mercado" "mercado" 3000 "2026-04-08")])]
    (is (= 2 (count (:transactions seen))))
    (is (= [["férias" 2 10000 50000] ["trabalho" 1 10000 0] ["casa" 1 0 7000]]
           (map (juxt :tag :count :income-cents :expense-cents)
                (:tags seen))))))

(def ^:private months
  "Generates the entries of April, by day."
  (gen/fmap
   #(sort-by :date %)
   (gen/vector
    (gen/let [direction   (gen/elements [:income :expense])
              category    (gen/elements (map :id category/builtins))
              amount      sample/amounts
              day         (gen/elements (sample/days-from
                                         30
                                         (sample/date "2026-04-01")))
              description (sample/texts 12)]
      (assoc (sample/spent description category amount "2026-04-01")
             :direction direction
             :date day))
    0
    30)))

(check/defspec spending-adds-up-to-the-expenses sample/tries
  (prop/for-all [entries months]
    (let [{:keys [summary spending balance]} (view entries)]
      (and (= (:expense-cents summary)
              (money/total (map :total-cents spending)))
           (= (:balance-cents summary)
              (- (:income-cents summary) (:expense-cents summary))
              (:balance-cents (last balance) 0))))))

(deftest a-search-counts-everything-and-lists-the-latest
  (let [day     (sample/date "2020-01-15")
        of-past (fn [ago]
                  (for [description ["FARMACIA" "Mercado"]]
                    (assoc (sample/spent description "saude" 100 "2020-01-15")
                           :date (calendar/add-months-to-date day (- ago)))))
        refund  (assoc (sample/earned "Estorno" "outro" 500 "1980-01-01")
                       :note "farmácia")
        found   (month/search {:text " farmácia "}
                              (concat (mapcat of-past (range 250)) [refund]))]
    (is (= 251 (:count found)))
    (is (= month/max-found (count (:transactions found))))
    (is (= day (:date (first (:transactions found)))))
    (is (= {:income-cents 500 :expense-cents 25000} (:totals found)))))

(check/defspec a-search-agrees-with-the-page-of-the-month sample/tries
  (prop/for-all [entries months
                 text (sample/texts 2)]
    (let [found (month/search {:text text} (map sample/recorded entries))
          seen  (view {:text text} entries)]
      (and (= (:transactions seen) (:transactions found))
           (= (summary/summarize (:transactions seen))
              (summary/summary-of (:totals found)))))))

(check/defspec a-search-in-parts-finds-the-same 30
  (prop/for-all [entries (gen/fmap #(into [] cat %) (gen/vector months 0 12))
                 cut gen/nat]
    (let [[newest oldest] (split-at cut entries)
          search          #(month/search month/everything %)]
      (= (search entries)
         (month/join (search newest) (search oldest))))))

;; Two months

(def ^:private before
  [(sample/spent "Mercado" "mercado" 30000 "2026-03-05")
   (sample/spent "Aluguel" "moradia" 90000 "2026-03-10")
   (sample/spent "Uber" "transporte" 5000 "2026-03-31")])

(def ^:private current
  [(sample/earned "Salário" "salario" 500000 "2026-04-05")
   (sample/spent "Mercado" "mercado" 42000 "2026-04-05")
   (sample/spent "Aluguel" "moradia" 90000 "2026-04-10")
   (sample/spent "Cinema" "lazer" 2000 "2026-04-20")])

(defn- changes-on
  [today]
  (change/compare-months (sample/date today) april current before))

(defn- amounts-of
  [changed]
  ((juxt :total-cents :previous-cents) changed))

(defn- categories-of
  [changes]
  (map (juxt :category :total-cents :previous-cents) (:categories changes)))

(deftest the-changes-between-two-months
  (testing "a month that is over counts whole"
    (let [changes (changes-on "2026-05-02")]
      (is (= (sample/month "2026-03") (:previous-month changes)))
      (is (nil? (:until changes)))
      (is (= [134000 125000] (amounts-of (:expense changes))))
      (is (= [["mercado" 42000 30000]
              ["transporte" 0 5000]
              ["lazer" 2000 0]]
             (categories-of changes)))))

  (testing "the month that is going on counts until today"
    (let [changes (changes-on "2026-04-15")]
      (is (= (sample/date "2026-04-15") (:until changes)))
      (is (= [132000 120000] (amounts-of (:expense changes))))
      (is (= [["mercado" 42000 30000]] (categories-of changes)))))

  (testing "the last day makes the month whole"
    (let [changes (changes-on "2026-04-30")]
      (is (nil? (:until changes)))
      (is (= 125000 (get-in changes [:expense :previous-cents]))))))

(check/defspec the-categories-explain-the-whole-difference sample/tries
  (prop/for-all
   [entries months
    others months
    today (gen/elements (sample/days-from 40 (sample/date "2026-04-01")))]
    (let [in-march   (map #(update % :date calendar/add-months-to-date -1)
                          others)
          changes    (change/compare-months today april entries in-march)
          told       (into #{} (map :category) (:categories changes))
         ;; What did not change is not listed, and explains nothing.
          not-listed (->> entries
                          (remove #(or (= :income (:direction %))
                                       (calendar/after? (:date %) today)
                                       (told (:category %))))
                          (map :amount-cents)
                          money/total)]
      (= (- (get-in changes [:expense :total-cents]) not-listed)
         (money/total (map :total-cents (:categories changes)))))))

;; History

(defn- archived
  [number month category direction amount]
  {:archive-id   (sample/id number)
   :month        (sample/month month)
   :category     category
   :direction    direction
   :amount-cents amount
   :count        1})

(deftest archives-months-and-spending
  (let [archives [{:id (sample/id 1)} {:id (sample/id 2)}]
        seen     (archive/history
                  archives
                  [(archived 2 "2026-05" "outro" :expense 3000)
                   (archived 2 "2026-05" "lazer" :expense 1000)
                   (archived 1 "2026-04" "outro" :income 10000)
                   (archived 1 "2026-04" "lazer" :expense 2000)])]
    (is (= 4 (:count seen)))
    (is (= 4000 (get-in seen [:summary :balance-cents])))
    (is (= [[8000 2] [-4000 2]]
           (map (juxt (comp :balance-cents :summary) :count)
                (:archives seen))))
    (is (= [[april 8000] [(sample/month "2026-05") 4000]]
           (map (juxt :month :accumulated-cents) (:months seen))))
    (is (= [3000 3000] (map :total-cents (:spending seen)))))
  (is (= [0 [] []] ((juxt :count :months :years) (archive/history [] [])))))

(deftest years-are-compared-by-the-months-that-they-have
  (is (= [{:year                  2025
           :month-count           3
           :summary               (summary-in 1000 200 2000)
           :monthly-income-cents  333
           :monthly-expense-cents 66}
          {:year                  2026
           :month-count           1
           :summary               (summary-in 500 0 0)
           :monthly-income-cents  500
           :monthly-expense-cents 0}]
         (:years (archive/history
                  []
                  [(archived 1 "2026-01" "outro" :income 500)
                   (archived 1 "2025-12" "outro" :expense 100)
                   (archived 1 "2025-01" "outro" :income 1000)
                   (archived 1 "2025-06" "outro" :expense 100)])))))
