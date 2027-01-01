(ns fintrack.ledger.backup-test
  (:require
   [clojure.test :refer [deftest is testing]]
   [fintrack.category :as category]
   [fintrack.ledger.backup :as backup]
   [fintrack.ledger.sample :as sample]))

(defn- own-category
  [number]
  (category/custom (sample/id number)))

(def ^:private whole
  "A backup with everything, as a client sends it."
  {:categories   [{:id (own-category 1) :label "Pets" :icon "x"}]
   :recurring    [{:id           (sample/id 2)
                   :description  "Aluguel"
                   :category     "moradia"
                   :direction    "saida"
                   :amount-cents 150000
                   :day          31}]
   :accounts     [{:id (sample/id 3) :name "Banco" :initial-cents -5}
                  {:id            (sample/id 4)
                   :name          "Cartão"
                   :initial-cents 0
                   :card          {:closing-day 25 :due-day 5}}]
   :transfers    [{:id           (sample/id 5)
                   :from         (sample/id 3)
                   :to           (sample/id 4)
                   :amount-cents 10
                   :date         "2026-04-12"}]
   :archives     [{:id            (sample/id 6)
                   :name          "2026-04.xlsx"
                   :origin        "fechamento"
                   :month         "2026-04"
                   :registered-on "2026-05-01"}]
   :transactions [{:id           (sample/id 7)
                   :description  "Ração"
                   :category     (own-category 1)
                   :direction    "saida"
                   :amount-cents 100
                   :date         "2026-04-10"
                   :archive-id   (sample/id 6)}]
   :receipts     [{:transaction-id (sample/id 7) :content "JVBERi0xLjc="}]})

(defn- restored
  [sent]
  (backup/check (sample/date "2026-04-15") (sample/sent backup/draft sent)))

(deftest an-empty-one-is-valid
  (is (every? empty? (vals (restored {})))))

(deftest one-with-everything-reads-back
  (let [written (backup/shown (restored whole))]
    (is (= (update-vals written count)
           {:categories   1
            :recurring    1
            :accounts     2
            :transfers    1
            :archives     1
            :transactions 1
            :receipts     1
            :coupons      0}))
    (is (= written (backup/shown (restored written))))))

(defn- installment
  [number size]
  {:installment {:plan-id (sample/id 9) :number number :count size}})

(def ^:private broken
  "Each list, what changes in its first item, and why it is not valid."
  [[:categories {:id "outro"} "a built-in category"]
   [:transactions {:category (own-category 99)} "an unknown category"]
   [:archives {:name "a\u0000"} "a name that the database refuses"]
   [:archives {:month nil} "a closing without a month"]
   [:transactions {:archive-id nil} "an open entry in a closed month"]
   [:transactions {:archive-id (sample/id 99)} "an unknown archive"]
   [:recurring {:day 40} "a day that no month has"]
   [:transactions (installment 3 2) "an installment out of its plan"]
   [:transactions (installment 1 3000000000) "too many installments"]
   [:transfers {:to (sample/id 3)} "a transfer to the same account"]
   [:accounts {:card {:closing-day 5}} "a card without a due day"]
   [:receipts {:transaction-id (sample/id 99)} "a receipt of nobody"]])

(deftest a-broken-item-is-told-by-its-place
  (doseq [[list-name change reason] broken]
    (testing reason
      ;; What depends on a broken item is broken too.
      (is (some #{(str (name list-name) "[0]")}
                (sample/fields-of
                 (restored (update-in whole [list-name 0] merge change))))))))
