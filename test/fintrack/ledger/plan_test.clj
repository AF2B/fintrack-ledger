(ns fintrack.ledger.plan-test
  (:require
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.plan :as plan]
   [fintrack.ledger.sample :as sample]
   [fintrack.money :as money]))

(def ^:private today (sample/date "2026-04-15"))

(defn- purchase
  [amount day]
  (sample/spent "Compra" "outro" amount day))

(defn- members
  "Returns a recorded plan. The identifier of each member is its number."
  [number amount day parts]
  (map-indexed (fn [place one]
                 (assoc (sample/recorded one (inc place))
                        :installment {:plan-id (sample/id number)
                                      :number  (inc place)
                                      :count   parts}))
               (plan/installments parts (purchase amount day))))

(defn- number-of
  [one]
  (get-in one [:installment :number]))

(deftest the-last-one-takes-the-cents-that-are-left
  (is (= [[3333 (sample/date "2026-01-31")]
          [3333 (sample/date "2026-02-28")]
          [3334 (sample/date "2026-03-31")]]
         (map (juxt :amount-cents :date)
              (plan/installments 3 (purchase 10000 "2026-01-31"))))))

(deftest what-cannot-be-divided
  (are [parts amount day field]
       (= [field] (sample/fields-of (plan/installments parts
                                                       (purchase amount day))))
    -1  100000 "2026-01-01" "installments"
    0   100000 "2026-01-01" "installments"
    1   100000 "2026-01-01" "installments"
    121 100000 "2026-01-01" "installments"
    3   2      "2026-01-01" "amount_cents"
    3   100    "2200-11-30" "date")
  (is (= 2 (count (plan/installments 2 (purchase 100 "2200-11-30"))))))

(deftest an-open-plan
  (let [open (plan/open-plans today (concat (members 1 60000 "2026-02-10" 6)
                                            (members 2 20000 "2026-01-10" 2)))]
    (is (= [[(sample/id 1) 3 3 30000 60000 (sample/month "2026-05")]]
           (map (juxt :id
                      :paid-count
                      :remaining-count
                      :remaining-cents
                      :total-cents
                      :next-month)
                (:plans open))))
    (is (= 30000 (:committed-cents open))))
  (let [long-one (plan/open-plans today (members 1 120000 "2026-04-10" 12))]
    (is (= [110000 30000]
           ((juxt :committed-cents :committed-soon-cents) long-one)))))

(deftest money-that-comes-in-is-not-a-commitment
  (let [sale (map #(assoc % :direction :income)
                  (members 1 60000 "2026-04-10" 6))
        open (plan/open-plans today
                              (concat sale (members 2 20000 "2026-04-10" 2)))]
    (is (= 2 (count (:plans open))))
    (is (= [10000 10000]
           ((juxt :committed-cents :committed-soon-cents) open)))))

(deftest a-deleted-installment-is-not-a-paid-one
  (are [deleted paid remaining]
       (= [[paid remaining]]
          (->> (members 1 100000 "2026-02-10" 10)
               (remove (comp deleted number-of))
               (plan/open-plans today)
               :plans
               (map (juxt :paid-count :remaining-count))))
    #{}    3 7
    #{10}  3 6
    #{5 7} 3 5
    #{1}   3 7))

(deftest a-closed-month-keeps-its-installment
  (let [kept (map #(cond-> % (= 2 (number-of %)) (assoc :archived? true))
                  (members 1 60000 "2026-04-10" 6))
        open (plan/open-plans today kept)]
    (is (= [4] (map :remaining-count (:plans open))))
    (is (= 40000 (:committed-cents open)))
    (is (= 50000 (get-in (plan/settle today kept) [:paid :amount-cents])))))

(deftest a-plan-that-is-settled
  (let [settle #(plan/settle (sample/date %) (members 1 30000 "2026-02-10" 3))]
    (are [day number amount removed]
         (let [found (settle day)]
           (= [(sample/id number) amount "Compra [QUITADO]" removed]
              [(get-in found [:paid :id])
               (get-in found [:paid :amount-cents])
               (get-in found [:paid :description])
               (count (:removed found))]))
      "2026-03-20" 2 20000 1
      "2026-01-05" 1 30000 2)
    (is (= :nothing-ahead (sample/error-of (settle "2026-04-30"))))))

(deftest nobody-pays-at-once-more-than-an-entry-can-have
  (let [large (map #(cond-> %
                      (= 2 (number-of %))
                      (assoc :amount-cents (- money/max-amount 100)))
                   (members 1 300 "2026-02-10" 3))
        day   (sample/date "2026-02-20")]
    (is (= money/max-amount
           (get-in (plan/settle day (rest large)) [:paid :amount-cents])))
    (is (= ["amount_cents"] (sample/fields-of (plan/settle day large))))))

(deftest the-next-installment-is-paid-before-its-time
  (let [anticipate #(plan/anticipate (sample/date %1)
                                     %2
                                     (members 1 30000 "2026-02-10" 3))
        moved      [(sample/id 2)
                    (sample/date "2026-02-20")
                    "Compra [ANTECIPADA]"]
        told       (juxt :id :date :description)]
    (is (= moved (told (anticipate "2026-02-20" nil))))
    (is (= moved (told (anticipate "2026-02-20" 2))))
    (is (= :plan-changed (sample/error-of (anticipate "2026-02-20" 3))))
    (is (= :nothing-ahead (sample/error-of (anticipate "2026-04-01" nil))))))

(def ^:private purchases
  "Generates how many installments there are, and what they add up to."
  (gen/let [parts  (gen/choose 2 120)
            amount (gen/choose parts 100000000)]
    [parts amount]))

(check/defspec the-parts-add-up-to-the-total sample/tries
  (prop/for-all [[parts amount] purchases]
    (let [found (plan/installments parts
                                   (purchase amount "2026-01-31"))]
      (and (= parts (count found))
           (= amount (money/total (map :amount-cents found)))))))

(check/defspec a-settled-plan-costs-the-same sample/tries
  (prop/for-all
   [[parts amount] purchases
    shift (gen/choose -3 125)]
    (let [every   (members 1 amount "2026-01-31" parts)
          day     (calendar/add-months-to-date (sample/date "2026-01-31") shift)
          settled (plan/settle day every)]
      (or (= :nothing-ahead (sample/error-of settled))
          (let [{:keys [paid removed]} settled

                gone (into #{(:id paid)} removed)
                kept (remove (comp gone :id) every)]
            (= amount
               (money/total (map :amount-cents (cons paid kept)))))))))
