(ns fintrack.ledger.service.forecasts-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world]
   [fintrack.service.testing :as testing]))

(use-fixtures :once world/with-service)

(defn- forecast
  [person]
  (world/fetch person "/months/forecast"))

(defn- expenses
  "Returns what goes out in each month of a forecast, in cents."
  [found]
  (map (comp :expense_cents :summary) (:months found)))

(defn- repeat-every-month
  [person one]
  (world/create person "/recurring" one))

(deftest ^:integration a-forecast-counts-what-is-already-known
  (let [me (world/somebody)]
    (world/record me (world/entry "Salário" "outro" "entrada" 100000
                                  "2025-12-05"))
    (repeat-every-month me (world/recurring "Aluguel" 30000 31))
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry "Notebook" "outro" "saida" 20000
                                      world/today)
                         :installments 2))
    (let [before (forecast me)]
      (is (= 100000 (:starting_cents before)))
      (is (= [["2026-04" 60000] ["2026-05" 20000] ["2026-06" -10000]
              ["2026-07" -40000] ["2026-08" -70000] ["2026-09" -100000]]
             (map (juxt :month :accumulated_cents) (:months before))))
      (is (= 1 (world/apply-in me "/recurring" "2026-04")))
      (is (= before (forecast me))
          "to record what was expected changes nothing")
      (is (= 0 (get-in (forecast (world/somebody))
                       [:months 0 :accumulated_cents]))))))

(deftest ^:integration a-forecast-starts-with-every-imported-entry
  (let [me (world/somebody)]
    (is (= 204 (world/import-files
                me
                [["banco.csv"
                  (str "Data;Descrição;Entrada;Saída\n31/03/2026;a;10,00;\n"
                       "10/04/2026;b;1000,00;\n20/05/2026;c;;1,00\n")]])))
    (world/record me (world/entry "d" "outro" "saida" 500 world/today))
    (let [found (forecast me)]
      (is (= 100900 (:starting_cents found)))
      (is (= 100400 (get-in found [:months 0 :accumulated_cents]))))))

(deftest ^:integration a-forecast-starts-with-the-money-of-the-accounts
  (let [me  (world/somebody)
        _   (world/account me "Banco" 50000)
        old (world/account me "Antiga" 700)]
    (world/create me "/accounts" (world/card "Cartão" 25 5))
    (world/record me (world/entry-in old "saida" 200 "2026-03-02"))
    (is (= 204 (world/status me :delete (str "/accounts/" old))))
    (is (= 50500 (:starting_cents (forecast me))))))

(deftest ^:integration an-applied-entry-is-not-expected-again
  ;; Somebody who removed or changed the entry of the month did it on purpose.
  (let [me   (world/somebody)
        _    (repeat-every-month me (world/recurring "Luz" 10000 20))
        _    (world/apply-in me "/recurring" "2026-04")
        path (first (world/paths-of me "2026-04"))]
    (is (= 204 (world/status me
                             :put
                             path
                             (world/entry "Luz" "moradia" "saida" 12345
                                          "2026-04-20"))))
    (is (= 12345 (first (expenses (forecast me)))))
    (is (= 204 (world/status me :delete path)))
    (world/record me (world/entry "x" "outro" "saida" 1 world/today))
    (is (= 204 (world/close me "2026-04")))
    (repeat-every-month me (world/recurring "Água" 500 20))
    (is (= [1 10500] (take 2 (expenses (forecast me))))
        "a closed month receives nothing else")))

(deftest ^:integration a-recurring-entry-is-expected-in-the-skipped-months
  (let [me (world/somebody)]
    (repeat-every-month me (world/recurring "Aluguel" 30000 20))
    (let [before (forecast me)]
      (is (= 1 (world/apply-in me "/recurring" "2026-07")))
      (is (= before (forecast me)))
      (is (= 1 (world/apply-in me "/recurring" "2026-05")))
      (is (= before (forecast me))))))

(deftest ^:integration a-forecast-waits-for-the-month-that-an-entry-starts-in
  (let [me     (world/somebody)
        source (world/record me (world/entry "Curso" "educacao" "saida" 30000
                                             "2026-06-10"))]
    (repeat-every-month me
                        (assoc (world/recurring "Curso" 30000 10)
                               :source source))
    (is (= [0 0 30000 30000 30000 30000] (expenses (forecast me))))))

(deftest ^:integration an-old-backup-still-tells-which-months-were-applied
  ;; Before the months were kept, a backup only told the last one.
  (let [me (world/somebody)]
    (repeat-every-month me (world/recurring "Luz" 10000 20))
    (world/apply-in me "/recurring" "2026-04")
    (world/apply-in me "/recurring" "2026-05")
    (world/status me
                  :put
                  (first (world/paths-of me "2026-04"))
                  (world/entry "Luz" "moradia" "saida" 12345 "2026-04-20"))
    (let [before (forecast me)
          backup (update (world/fetch me "/backup")
                         :recurring
                         (partial mapv #(dissoc % :applied_months)))]
      (is (= 204 (world/status me :put "/backup" backup)))
      (is (= before (forecast me))))))

(deftest ^:integration a-recurring-entry-is-expected-again-after-the-clearing
  ;; What is in a closed month was applied, and stays.
  (let [me (world/somebody)]
    (repeat-every-month me (world/recurring "Aluguel" 30000 20))
    (world/apply-in me "/recurring" "2026-03")
    (is (= 204 (world/close me "2026-03")))
    (let [before (forecast me)]
      (world/apply-in me "/recurring" "2026-04")
      (world/apply-in me "/recurring" "2026-05")
      (is (= 204 (world/status me :delete "/transactions")))
      (is (= before (forecast me)))
      (is (= 30000 (first (expenses before))))
      (is (= "2026-03" (:last_month (first (world/fetch me "/recurring"))))))))

(deftest ^:integration upcoming-expenses
  (let [me       (world/somebody)
        upcoming #(world/fetch me "/transactions/upcoming")]
    (is (= [] (:expenses (upcoming))))
    (repeat-every-month me (world/recurring "Luz" 10000 20))
    (is (= 7 (:days (upcoming))))
    (is (= [false] (map :recorded (:expenses (upcoming)))))
    (world/apply-in me "/recurring" "2026-04")
    (is (= [[true "2026-04-20"]]
           (map (juxt :recorded :date) (:expenses (upcoming)))))))

(deftest ^:integration what-can-be-spent-today
  (let [me    (world/somebody)
        path  "/transactions/allowance"
        found #(world/fetch me (str path "?reserved_cents=10000"))
        bank  (world/account me "Banco" 100000)
        card  (world/create me "/accounts" (world/card "Cartão" 25 5))]
    (world/record me (world/entry-in card "saida" 20000 "2026-04-02"))
    (world/record me (world/entry-in bank "saida" 5000 "2026-04-20"))
    (repeat-every-month me (world/recurring "Aluguel" 30000 28))
    (let [before (found)]
      (is (= [100000 35000 "2026-05-15" "2026-05-05"]
             ((juxt :cash_cents :amount_cents :until :tightest_day) before)))
      (is (= [["entry" -5000 true]
              ["entry" -30000 false]
              ["statement" -20000 true]]
             (map (juxt :cause :change_cents :recorded) (:movements before)))))
    (world/status me
                  :post
                  "/transfers"
                  (world/transfer bank card 20000 "2026-04-18"))
    (let [paid (found)]
      (is (= 35000 (:amount_cents paid))
          "to pay before the due day changes nothing")
      (is (= ["transfer" "entry" "entry"] (map :cause (:movements paid)))))
    (is (= [422 ["reserved_cents"]]
           (world/refused-fields me :get (str path "?reserved_cents=-1"))))
    (is (= 0 (:amount_cents (world/fetch (world/somebody) path))))))

(deftest ^:integration a-simulation-compares-and-records-nothing
  (let [me   (world/somebody)
        card (world/create me "/accounts" (world/card "Cartão" 25 5))]
    (world/record me (world/entry "Mercado" "mercado" "saida" 30000
                                  "2026-03-05"))
    (world/record me (world/entry "Mercado" "mercado" "saida" 10000
                                  world/today))
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry "Notebook" "outro" "saida" 30000
                                      "2026-02-10")
                         :installments 3))
    (repeat-every-month me (world/recurring "Aluguel" 5000 5))
    (world/apply-in me "/recurring" "2026-03")
    (let [before (world/fetch me "/backup")
          {:keys [living_cents current changed cards]}
          (testing/data
           (testing/ask me
                        :post
                        "/months/simulation"
                        {:months    3
                         :purchases [{:amount_cents 60000
                                      :installments 2
                                      :date         world/today
                                      :account      card}]}))]
      (is (= 30000 living_cents) "without the plan and the recurring entry")
      (is (= [(+ 10000 10000 20000 5000) (+ 30000 5000)]
             (take 2 (expenses current))))
      (is (= 65000 (second (expenses changed))))
      (is (= "2026-04" (:negative_month changed)))
      (is (= [30000 30000] (map :changed_cents cards)))
      (is (= before (world/fetch me "/backup"))))))

(deftest ^:integration a-simulation-refuses-what-it-does-not-know
  (let [me (world/somebody)]
    (doseq [[wanted body]
            [[422 {}]
             [400 {:months 1 :x 1}]
             [422 {:months    1
                   :recurring [{:id           world/unknown-id
                                :amount_cents 0
                                :from         "2026-05"}]}]
             [422 {:months      6
                   :settlements [{:plan_id      world/unknown-id
                                  :amount_cents 1}]}]]]
      (is (= wanted (world/status me :post "/months/simulation" body))
          (pr-str body)))))
