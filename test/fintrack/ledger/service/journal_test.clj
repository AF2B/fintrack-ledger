(ns fintrack.ledger.service.journal-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world])
  (:import
   (java.time LocalDate ZoneOffset)))

(set! *warn-on-reflection* true)

(use-fixtures :once world/with-service)

(def ^:private page-size 30)

(def ^:private market
  (world/entry "Mercado" "alimentacao" "saida" 10000 world/today))

(defn- journal-of
  [person]
  (world/fetch person "/transactions/journal"))

(defn- undo-path
  "Returns the address that undoes one of the actions, by its place."
  [journal place]
  (str "/transactions/journal/" (get-in journal [:actions place :id]) "/undo"))

(defn- undo
  [person journal place]
  (world/status person :post (undo-path journal place) {}))

(deftest ^:integration any-action-is-undone-from-the-last-one
  (let [me     (world/somebody)
        id     (world/record me market)
        path   (str "/transactions/" id)
        dearer (assoc market :amount_cents 20000)]
    (is (= 204 (world/status me :put path dearer)))
    (is (= 204 (world/status me :put path dearer)) "nothing changed")
    (is (= 204 (world/status me :delete path)))
    (let [{:keys [actions] :as journal} (journal-of me)

          [removed changed created] (map (comp first :entries) actions)]
      (is (= [[1 0 0 true] [0 1 0 false] [0 0 1 false]]
             (map (juxt :removed :changed :created :can_undo) actions)))
      (is (= [10000 20000]
             (map (comp :amount_cents changed) [:before :after])))
      (is (nil? (:after removed)))
      (is (nil? (:before created)))
      (is (= 204 (undo me journal 0)))
      (is (= [[id 20000]] (map (juxt :id :amount_cents)
                               (:transactions (world/month me "2026-04")))))
      (is (= 404 (world/status me :post (str path "/restore")))
          "what came back is not deleted anymore")
      (is (= [409 "changed_since"]
             (world/refusal me :post (undo-path journal 1) {}))))))

(deftest ^:integration an-undone-action-is-undone-too
  (let [me (world/somebody)]
    (world/record me market)
    (is (= 204 (undo me (journal-of me) 0)))
    (is (= 0 (world/count-of me "2026-04")))
    (is (= 204 (undo me (journal-of me) 0)))
    (is (= 1 (world/count-of me "2026-04")))
    (is (= [true false false]
           (map :can_undo (:actions (journal-of me)))))))

(deftest ^:integration what-a-settled-plan-changed-comes-back
  (let [me (world/somebody)]
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry "Notebook" "outro" "saida" 90000
                                      world/today)
                         :installments 3))
    (let [before (world/month me "2026-04")
          plan   (get-in before [:transactions 0 :installment :plan_id])]
      (is (= 204 (world/status me
                               :post
                               (str "/installment-plans/" plan "/settle"))))
      (is (= 0 (world/count-of me "2026-05")))
      (let [journal (journal-of me)]
        (is (= [2 1] ((juxt :removed :changed) (first (:actions journal)))))
        (is (= 204 (undo me journal 0)))
        (is (= before (world/month me "2026-04")))
        (is (= 1 (world/count-of me "2026-05")))))))

(deftest ^:integration a-recurring-entry-is-expected-again
  (let [me             (world/somebody)
        applied-months #(:applied_months (first (world/fetch me "/recurring")))]
    (world/create me "/recurring" (world/recurring "Aluguel" 150000 5))
    (is (= 1 (world/apply-in me "/recurring" "2026-04")))
    (is (= 204 (undo me (journal-of me) 0)))
    (is (= [] (applied-months)))
    (is (= 204 (undo me (journal-of me) 0)))
    (is (= ["2026-04"] (applied-months)))
    (is (= 0 (world/apply-in me "/recurring" "2026-04")))))

(deftest ^:integration nobody-undoes-what-is-closed-or-not-theirs
  (let [me       (world/somebody)
        stranger (world/somebody)
        _        (world/record me market)
        journal  (journal-of me)]
    (is (= 404 (undo stranger journal 0)))
    (is (= [] (:actions (journal-of stranger))))
    (is (= 404 (world/status me
                             :post
                             (str "/transactions/journal/"
                                  world/unknown-id
                                  "/undo"))))
    (is (= 204 (world/close me "2026-04")))
    (is (= [409 "month_closed"]
           (world/refusal me :post (undo-path journal 0) {})))
    (is (= 204 (world/reopen me "2026-04")))
    (is (= 204 (undo me journal 0)))))

(deftest ^:integration closing-and-importing-change-no-entry
  (let [me (world/somebody)]
    (world/record me market)
    (is (= 204 (world/close me "2026-04")))
    (is (= 204 (world/reopen me "2026-04")))
    (is (= 204 (world/import-files
                me
                [["2025.csv"
                  "Data;Descrição;Valor\n10/01/2025;Mercado;-10,00\n"]])))
    (is (= 1 (count (:actions (journal-of me)))))))

(deftest ^:integration a-month-as-it-was-on-another-day
  (let [me      (world/somebody)
        _       (world/record me market)
        now     (LocalDate/now ZoneOffset/UTC)
        day     #(str (.plusDays now %))
        path    #(str "/transactions/journal/month?month=2026-04&on=" %)
        compared #(world/fetch me (path %))]
    (let [yesterday (compared (day -1))]
      (is (= 0 (get-in yesterday [:before :count])))
      (is (= 10000 (get-in yesterday [:after :expense_cents])))
      (is (= [[nil "Mercado"]]
             (map (juxt :before (comp :description :after))
                  (:differences yesterday)))))
    (let [same (compared (str (day -2) "&until=" (day -1)))]
      (is (= 0 (get-in same [:after :expense_cents])))
      (is (= [] (:differences same))))
    (let [ahead (compared (day 1))]
      (is (= 1 (get-in ahead [:before :count])))
      (is (= [] (:differences ahead))))
    (is (= [422 ["on"]] (world/refused-fields me :get (path (day -400)))))
    (is (= [422 ["until"]]
           (world/refused-fields me
                                 :get
                                 (path (str (day 0) "&until=" (day -1))))))))

(deftest ^:integration erasing-everything-leaves-nothing-behind
  (let [me (world/somebody)]
    (world/record me market)
    (is (= 204 (world/status me :delete "/transactions")))
    (is (= [] (:actions (journal-of me))))
    (world/record me market)
    (is (= 204 (world/status me
                             :put
                             "/backup"
                             (world/file-at me "/backup"))))
    (is (= [] (:actions (journal-of me))))
    (world/record me market)
    (is (= 1 (count (:actions (journal-of me))))
        "the next action is known again")))

(deftest ^:integration a-long-journal-has-pages
  (let [me (world/somebody)]
    (doseq [amount (range 1 (+ 2 page-size))]
      (world/record me (assoc market :amount_cents amount)))
    (let [newest (journal-of me)
          oldest (world/fetch me
                              (str "/transactions/journal?before="
                                   (:next newest)))]
      (is (= page-size (count (:actions newest))))
      (is (= [1] (map #(get-in % [:entries 0 :after :amount_cents])
                      (:actions oldest))))
      (is (nil? (:next oldest))))))
