(ns fintrack.ledger.service.plans-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world]
   [fintrack.service.testing :as testing]))

(use-fixtures :once world/with-service)

(defn- plans
  [person]
  (world/fetch person "/installment-plans"))

(defn- create-plan
  "Creates a plan and returns its address."
  [person amount installments day]
  (world/create person
                "/installment-plans"
                (assoc (world/entry "Notebook" "outro" "saida" amount day)
                       :installments installments))
  (str "/installment-plans/" (get-in (plans person) [:plans 0 :id])))

(defn- balance-of
  [person month]
  (get-in (world/month person month) [:summary :balance_cents]))

(deftest ^:integration a-plan-is-anticipated-and-settled
  (let [me     (world/somebody)
        path   (create-plan me 10000 3 "2026-04-10")
        act    #(world/status %1 :post (str path %2))
        [june] (:transactions (world/month me "2026-06"))]
    (is (= 6667 (:committed_cents (plans me))))
    (is (= 3334 (:amount_cents june)))
    (is (= 3 (get-in june [:installment :number])))
    (is (= 404 (act (world/somebody) "/settle")))
    (is (= 204 (act me "/anticipate")))
    (is (= 1 (get-in (plans me) [:plans 0 :remaining_count])))
    (is (= 2 (world/count-of me "2026-04")))
    (is (= 204 (act me "/settle")))
    (is (= [] (:plans (plans me))))
    (is (= 2 (world/count-of me "2026-04")))
    (is (= -10000 (balance-of me "2026-04")))
    (is (= 0 (world/count-of me "2026-06")))
    (is (= 409 (act me "/settle")))))

(deftest ^:integration a-plan-is-removed
  (let [me   (world/somebody)
        path (create-plan me 10000 2 "2026-04-10")]
    (is (= 404 (world/status (world/somebody) :delete path)))
    (is (= 204 (world/status me :delete path)))
    (is (= 404 (world/status me :delete path)))
    (is (= 0 (world/count-of me "2026-04")))
    (is (= 422 (world/status me
                             :post
                             "/installment-plans"
                             (assoc (world/entry "x" "outro" "saida" 100
                                                 world/today)
                                    :installments 121))))))

(deftest ^:integration a-plan-across-a-closed-month
  (let [me   (world/somebody)
        path (create-plan me 30000 3 "2026-03-10")]
    (is (= 204 (world/close me "2026-04")))
    (is (= 2 (get-in (plans me) [:plans 0 :paid_count])))
    (is (= 409 (world/status me :post (str path "/settle"))))
    (is (= 409 (world/status me :post (str path "/anticipate"))))
    (is (= 204 (world/status me :delete path)))
    (is (= 1 (world/count-of me "2026-04")))
    (is (= 0 (world/count-of me "2026-05")))))

(deftest ^:integration a-repeated-anticipation-moves-one-installment
  (let [me         (world/somebody)
        path       (create-plan me 30000 3 world/today)
        anticipate #(str path "/anticipate" %)]
    (is (= 204 (world/status me :post (anticipate "?remaining=2"))))
    (is (= [409 "plan_changed"]
           (world/refusal me :post (anticipate "?remaining=2"))))
    (is (= 2 (world/count-of me "2026-04")))
    (is (= 400 (world/status me :post (anticipate "?remaining=x"))))
    (is (= 204 (world/status me :post (anticipate ""))))
    (is (= 3 (world/count-of me "2026-04")))))

(deftest ^:integration recurring-entries-are-recorded-once
  (let [me     (world/somebody)
        rent   (world/recurring "Aluguel" 150000 31)
        rented (world/create me "/recurring" rent)]
    (is (= 409 (world/status me :post "/recurring" rent)))
    (is (= 201 (world/status me
                             :post
                             "/recurring"
                             (world/recurring "Internet" 10000 10))))
    (world/record me
                  (world/entry "Internet" "moradia" "saida" 10000 "2026-04-10"))
    (is (= 1 (world/apply-in me (str "/recurring/" rented) "2026-04")))
    (is (= 0 (world/apply-in me "/recurring" "2026-04")))
    (is (= ["2026-04-10" "2026-04-30"]
           (map :date (:transactions (world/month me "2026-04")))))
    (is (= 2 (world/apply-in me "/recurring" "2026-05")))
    (is (= 0 (world/apply-in (world/somebody) "/recurring" "2026-04")))
    (is (= "2026-05" (:last_month (second (world/fetch me "/recurring")))))))

(deftest ^:integration the-same-fee-repeats-in-two-accounts
  (let [me     (world/somebody)
        fee    (world/recurring "Tarifa" 1000 5)
        repeats #(world/status me :post "/recurring" %)
        bank   (world/account me "Banco" 0)]
    (is (= 201 (repeats (assoc fee :account bank))))
    (is (= 409 (repeats (assoc fee :account bank))))
    (is (= 409 (repeats fee)))
    (is (= 201 (repeats (assoc fee
                               :account
                               (world/account me "Outro banco" 0)))))
    (is (= 2 (world/apply-in me "/recurring" "2026-04")))
    (is (= 0 (world/apply-in me "/recurring" "2026-04")))
    (is (= {"Banco" -1000 "Outro banco" -1000} (world/balances me)))))

(deftest ^:integration an-entry-repeats-from-its-month-on
  (let [me       (world/somebody)
        source   (world/record me (world/entry "Luz" "moradia" "saida" 12345
                                               "2026-04-10"))
        repeated #(assoc (world/recurring "Luz" % 12) :source source)]
    (is (= 404 (world/status (world/somebody)
                             :post
                             "/recurring"
                             (repeated 12000))))
    (let [created (world/create me "/recurring" (repeated 12000))]
      (is (= "2026-04" (:last_month (first (world/fetch me "/recurring")))))
      (is (= 0 (world/apply-in me "/recurring" "2026-04"))
          "the month already has it, with another amount")
      (is (= 0 (world/apply-in me "/recurring" "2026-03"))
          "it had not started")
      (is (= 1 (world/apply-in me "/recurring" "2026-05")))
      (is (= 409 (world/status me :post "/recurring" (repeated 1))))
      (is (= 204 (world/status me :delete (str "/recurring/" created))))
      (is (= 201 (world/status me :post "/recurring" (repeated 1))))
      (is (= 1 (count (world/fetch me "/recurring")))))))

(deftest ^:integration history-does-not-repeat
  (let [me    (world/somebody)
        _     (world/import-files
               me
               [["antigo.csv" "Data;Descrição;Valor\n10/04/2026;Luz;-10,00\n"]])
        light (world/recurring "Luz" 1000 10)
        [old] (world/fetch me "/archives/transactions")]
    (is (some? (:id old)))
    (is (= 409 (world/status me
                             :post
                             "/recurring"
                             (assoc light :source (:id old)))))
    (is (= 201 (world/status me :post "/recurring" light)))
    (is (= 1 (world/apply-in me "/recurring" "2026-04")))
    (is (= 1 (world/count-of me "2026-04")))))

(deftest ^:integration entries-that-only-look-alike
  (let [me    (world/somebody)
        moved (world/recurring "Transferência" 10000 10)]
    (doseq [one [moved
                 (assoc moved :direction "entrada")
                 (world/recurring "Aluguel" 150000 5)]]
      (is (= 201 (world/status me :post "/recurring" one))))
    ;; The month has the same rent only in an imported file, which is history.
    (world/record me (world/entry "Aluguel" "moradia" "saida" 150000
                                  "2026-04-05"))
    (let [file (world/file-at me "/months/2026-04/export")]
      (is (= 204 (world/status me :delete "/transactions")))
      (is (= 204 (world/import-files me [["antigo.xlsx" file]]))))
    (is (= 3 (world/apply-in me "/recurring" "2026-04")))
    (is (= 0 (world/apply-in me "/recurring" "2026-04")))
    (is (= 3 (world/count-of me "2026-04")))))

(deftest ^:integration a-recurring-entry-is-changed-and-removed
  (let [me     (world/somebody)
        path   (str "/recurring/"
                    (world/create me
                                  "/recurring"
                                  (world/recurring "Aluguel" 150000 5)))
        change #(world/status me
                              :put
                              path
                              (world/recurring "Aluguel" 160000 %))]
    (is (= 1 (world/apply-in me "/recurring" "2026-04")))
    (is (= 204 (change 5)))
    (is (= 422 (change 0)))
    (is (= 0 (world/apply-in me "/recurring" "2026-04")))
    (is (= [150000]
           (map :amount_cents (:transactions (world/month me "2026-04")))))
    (is (= 404 (world/status (world/somebody) :delete path)))
    (is (= 204 (world/status me :delete path)))
    (is (= 404 (world/status me :post (str path "/apply?month=2026-04"))))
    (is (= 1 (world/count-of me "2026-04")))))

(deftest ^:integration a-recurring-entry-does-not-become-equal-to-another
  (let [me   (world/somebody)
        rent #(world/recurring "Aluguel" 150000 %)
        _    (world/create me "/recurring" (rent 5))
        path (str "/recurring/" (world/create me "/recurring" (rent 6)))]
    (is (= 409 (world/status me :put path (rent 5))))
    (is (= 204 (world/status me :put path (rent 6))))
    (is (= 404 (world/status (world/somebody) :put path (rent 6))))))

(deftest ^:integration the-summary-is-only-of-one-person
  (let [me      (world/somebody)
        expense #(:expense_cents (testing/data
                                  (testing/ask % :get "/recurring/summary")))]
    (world/create me "/recurring" (world/recurring "Aluguel" 1500 10))
    (is (= 1500 (expense me)))
    (is (= 0 (expense (world/somebody))))))
