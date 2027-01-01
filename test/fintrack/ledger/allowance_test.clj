(ns fintrack.ledger.allowance-test
  (:require
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.allowance :as allowance]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.sample :as sample]
   [fintrack.money :as money]))

(def ^:private today (sample/date "2026-04-10"))
(def ^:private salary (sample/repeating 1 "Salário" :income 900 30))
(def ^:private rent (sample/repeating 2 "Aluguel" :expense 300 20))

(def ^:private nobody
  {:starting-cents 0
   :entries        []
   :recurring      []
   :accounts       []
   :card-entries   []
   :transfers      []
   :reserved-cents 0})

(defn- allowed
  "Returns what somebody can spend today."
  [known]
  (allowance/allow today (merge nobody known)))

(deftest everything-when-nothing-is-ahead
  (is (= {:amount-cents   1000
          :missing-cents  0
          :cash-cents     1000
          :reserved-cents 0
          :until          (sample/date "2026-05-10")
          :tightest-day   today
          :income         nil
          :late           []
          :movements      []}
         (allowed {:starting-cents 1000}))))

(deftest the-bills-until-the-salary-are-left-out
  (let [found (allowed
               {:starting-cents 1000
                :recurring      [salary rent]
                :entries        (map sample/recorded
                                     [(sample/spent "Mercado"
                                                    "mercado"
                                                    200
                                                    "2026-04-08")
                                      (sample/spent "Dentista"
                                                    "saude"
                                                    150
                                                    "2026-04-25")
                                      (sample/spent "Viagem"
                                                    "lazer"
                                                    400
                                                    "2026-04-30")])})]
    (is (= [800 350] ((juxt :cash-cents :amount-cents) found)))
    (is (= [(sample/date "2026-04-29") (sample/date "2026-04-25")]
           ((juxt :until :tightest-day) found)))
    (is (= "Salário" (:description (:income found))))
    (is (= [{:date         (sample/date "2026-04-20")
             :description  "Aluguel"
             :cause        :entry
             :change-cents -300
             :recorded?    false}
            {:date         (sample/date "2026-04-25")
             :description  "Dentista"
             :cause        :entry
             :change-cents -150
             :recorded?    true}]
           (:movements found)))))

(deftest a-small-income-does-not-end-the-wait
  (let [space (sample/repeating 3 "Aluguel da vaga" :income 50 12)
        found (allowed {:starting-cents 500 :recurring [salary rent space]})]
    (is (= [250 (sample/date "2026-04-29")]
           ((juxt :amount-cents :until) found)))
    (is (= [50 -300] (map :change-cents (:movements found))))))

(deftest an-income-that-did-not-arrive-does-not-count
  (let [late  (sample/repeating 1 "Salário" :income 900 5)
        found (allowed {:starting-cents 100 :recurring [late]})]
    (is (= 100 (:amount-cents found)))
    (is (= [(sample/date "2026-04-05")] (map :date (:late found))))
    (is (= (sample/date "2026-05-05") (:date (:income found))))))

(deftest a-late-bill-is-paid-today
  (let [light (sample/repeating 1 "Luz" :expense 80 5)
        found (allowed {:starting-cents 1000 :recurring [light]})]
    ;; And again in the next month.
    (is (= [[today false] [(sample/date "2026-05-05") false]]
           (map (juxt :date :recorded?) (:movements found))))
    (is (= 840 (:amount-cents found)))))

(deftest what-is-missing-is-told
  (is (= [0 230 (sample/date "2026-04-20")]
         ((juxt :amount-cents :missing-cents :tightest-day)
          (allowed
           {:starting-cents 100 :reserved-cents 30 :recurring [rent]})))))

;; Credit cards

(def ^:private card-id (sample/id 7))
(def ^:private card {:closing-day 25 :due-day 5})

(defn- with-card
  "Somebody with 1.000 in the bank, and purchases on a card.
   - bought: the day and the price of each purchase
   - balance: the balance of the card"
  [bought balance]
  (let [purchases (for [[day price] bought]
                    (-> (sample/spent "Livro" "outro" price day)
                        sample/recorded
                        (entry/in-account card-id)))
        [old recent] (split-with #(calendar/before? (:date %)
                                                    (sample/date "2026-04-01"))
                                 purchases)]
    {:starting-cents (- 1000 (money/total (map :amount-cents old)))
     :entries        recent
     :card-entries   purchases
     :accounts       [(assoc (sample/account 7 "Cartão" false)
                             :card card
                             :balance-cents balance
                             :scheduled-cents 0)]}))

(deftest a-statement-leaves-on-its-due-day
  ;; The purchases of March are in the statement that closed on March 25.
  (let [found (allowed (with-card [["2026-03-10" 120] ["2026-04-02" 70]]
                         -190))]
    (is (= [1000 810] ((juxt :cash-cents :amount-cents) found)))
    (is (= [[today "Cartão" :statement -120]
            [(sample/date "2026-05-05") "Cartão" :statement -70]]
           (map (juxt :date :description :cause :change-cents)
                (:movements found))))))

(deftest a-payment-that-is-already-scheduled-counts-once
  (let [found (allowed
               (-> (with-card [["2026-03-10" 120]] -120)
                   (assoc-in [:accounts 0 :scheduled-cents] 120)
                   (assoc :transfers [{:id           (sample/id 20)
                                       :from         (sample/id 8)
                                       :to           card-id
                                       :amount-cents 120
                                       :date         (sample/date "2026-04-18")
                                       :note         ""}])))]
    (is (= [[(sample/date "2026-04-18") :transfer -120]]
           (map (juxt :date :cause :change-cents) (:movements found))))
    (is (= 880 (:amount-cents found)))))

(deftest what-repeats-on-the-card-is-in-its-statement
  (let [streaming (assoc (sample/repeating 9 "Streaming" :expense 40 20)
                         :account card-id)]
    (is (= [[(sample/date "2026-05-05") -110]]
           (->> (assoc (with-card [["2026-04-02" 70]] -70)
                       :recurring [streaming])
                allowed
                :movements
                (map (juxt :date :change-cents)))))))

(defn- dues
  "Returns what the card asks for.
   - owed: what it owes today
   - initial: what it started with
   - charges: the entries of the card"
  [owed
   initial
   charges]
  (card/dues card
             today
             {:balance-cents (- owed) :scheduled-cents 0}
             initial
             (map card/charge-of charges)))

(deftest a-refund-is-taken-from-the-next-statements
  ;; It comes back after the open statement closes.
  (is (= [["2026-03-05" 0]
          ["2026-04-05" 0]
          ["2026-05-05" 100]
          ["2026-06-05" 0]
          ["2026-07-05" 0]
          ["2026-08-05" 0]]
         (map (juxt (comp str :on) :amount-cents)
              (dues 100
                    0
                    [(sample/spent "x" "outro" 100 "2026-04-02")
                     (sample/earned "x" "outro" 30 "2026-04-28")])))))

(deftest a-debt-from-before-the-card-was-registered-has-no-day
  (doseq [bought [0 25]]
    (is (= bought
           (->> (when (pos? bought)
                  [(sample/spent "x" "outro" bought "2026-04-02")])
                (dues (+ 500 bought) -500)
                (map :amount-cents)
                money/total)))))

;; Anybody

(def ^:private prices (gen/choose 1 1000))

(check/defspec the-statements-ask-for-what-is-owed sample/tries
  (prop/for-all
   [bought (gen/vector (gen/tuple (gen/elements
                                   (sample/days-from 120
                                                     (sample/date
                                                      "2026-02-01")))
                                  prices)
                       0
                       20)
    paid (gen/choose 0 3000)]
    (let [total-of  #(money/total (map second %))
          [later already] ((juxt filter remove)
                           #(calendar/after? (first %) today)
                           bought)
          found     (dues (- (total-of already) paid)
                          0
                          (for [[day price] bought]
                            (assoc (sample/spent "x" "outro" price "2026-04-01")
                                   :date day)))]
      (and (= (max 0 (- (+ (total-of already) (total-of later)) paid))
              (money/total (map :amount-cents found)))
           (not-any? (comp neg? :amount-cents) found)))))

(def ^:private anybody
  (let [directions (gen/elements [:income :expense])]
    (gen/let [starting (gen/choose -5000 50000)
              entries  (gen/vector
                        (gen/tuple directions
                                   prices
                                   (gen/elements
                                    (sample/days-from 61
                                                      (sample/date
                                                       "2026-04-01"))))
                        0
                        15)
              repeated (gen/vector
                        (gen/tuple directions prices (gen/choose 1 31))
                        0
                        6)]
      {:starting-cents starting
       :entries        (for [[direction amount day] entries]
                         (assoc (sample/recorded
                                 (sample/spent "Avulso"
                                               "outro"
                                               amount
                                               "2026-04-01"))
                                :direction direction
                                :date day))
       :recurring      (map-indexed
                        (fn [number [direction amount day]]
                          (sample/repeating number "Fixo" direction amount day))
                        repeated)})))

(check/defspec the-amount-is-the-largest-one sample/tries
  ;; Spending it leaves every day at zero or more, and one more cent does not.
  (prop/for-all
   [known anybody]
    (let [{:keys [amount-cents missing-cents]} (allowed known)

          spending (fn [more]
                     ((juxt :amount-cents :missing-cents)
                      (allowed (update known
                                       :starting-cents
                                       -
                                       amount-cents
                                       more))))]
      (if (pos? missing-cents)
        (zero? amount-cents)
        (= [[0 0] [0 1]] [(spending 0) (spending 1)])))))

(check/defspec what-is-put-aside-leaves-the-amount sample/tries
  (prop/for-all
   [known anybody
    aside prices]
    (let [net #(- (:amount-cents %) (:missing-cents %))]
      (= (- (net (allowed known)) aside)
         (net (allowed (assoc known :reserved-cents aside)))))))
