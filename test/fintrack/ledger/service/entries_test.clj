(ns fintrack.ledger.service.entries-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world]
   [fintrack.service.testing :as testing]))

(use-fixtures :once world/with-service)

(def ^:private unknown-category (str "custom-" world/unknown-id))

(deftest ^:integration life-of-an-entry
  (let [me (world/somebody)]
    (world/record me (world/entry "Salário" "outro" "entrada" 500000
                                  "2026-04-01"))
    (world/record me (world/entry " Mercado " "alimentacao" "saida" 30000
                                  "2026-04-30"))
    (world/record me (world/entry "Maio" "outro" "saida" 1 "2026-05-01"))
    (let [april  (world/month me "2026-04")
          market (second (world/paths-of me "2026-04"))]
      (is (= 2 (:count april)))
      (is (= 470000 (get-in april [:summary :balance_cents])))
      (is (= "Mercado" (get-in april [:transactions 1 :description])))
      (is (= 204 (world/status me
                               :put
                               market
                               (world/entry "Feira" "alimentacao" "saida" 20000
                                            "2026-04-29"))))
      (let [filtered (world/month me "2026-04&search=FEI&direction=saida")]
        (is (= ["Feira"] (map :description (:transactions filtered))))
        (is (= 480000 (get-in filtered [:summary :balance_cents]))))
      (is (= 204 (world/status me :delete market)))
      (is (= 404 (world/status me :delete market)))
      (is (= 1 (world/count-of me "2026-04")))
      (is (= 204 (world/status me :delete "/transactions")))
      (is (= 0 (world/count-of me "2026-04"))))))

(deftest ^:integration nobody-sees-what-is-not-theirs
  (let [me       (world/somebody)
        stranger (world/somebody)
        one      (world/entry "x" "outro" "saida" 1 world/today)
        path     (str "/transactions/" (world/record me one))]
    (is (= 0 (world/count-of stranger "2026-04")))
    (is (= 404 (world/status stranger :put path one)))
    (is (= 404 (world/status stranger :delete path)))
    (is (= 204 (world/status stranger :delete "/transactions")))
    (is (= 1 (world/count-of me "2026-04")))
    (is (= 401 (world/status (dissoc me :owner) :get "/months")))))

(deftest ^:integration months-have-the-current-and-the-next-one
  (let [me (world/somebody)]
    (is (= {:current "2026-04" :months ["2026-05" "2026-04"]}
           (world/fetch me "/months")))
    (world/record me (world/entry "x" "outro" "saida" 1 "2026-06-01"))
    (world/record me (world/entry "x" "outro" "saida" 1 "2025-12-01"))
    (is (= ["2026-06" "2026-05" "2026-04" "2025-12"]
           (:months (world/fetch me "/months"))))))

(deftest ^:integration what-is-not-valid-is-refused
  (let [me  (world/somebody)
        one (world/entry "x" "outro" "saida" 1 world/today)]
    (is (= 400 (world/status me :get "/transactions")))
    (is (= 400 (world/status me
                             :get
                             "/transactions?month=2026-04&direction=x")))
    (is (= 400 (world/status me :post "/transactions" {:unknown 1})))
    (is (= 400 (world/status me
                             :post
                             "/transactions"
                             (assoc one :category "nope"))))
    (is (= 413 (world/status me
                             :post
                             "/transactions"
                             (byte-array (* 2 1024 1024)))))
    (is (= 404 (world/status me :delete "/transactions/nope")))
    (is (= [422 ["description" "amount_cents"]]
           (world/refused-fields me
                                 :post
                                 "/transactions"
                                 (assoc one
                                        :description " "
                                        :amount_cents 0))))))

(deftest ^:integration a-character-that-the-database-refuses
  (let [me (world/somebody)]
    (doseq [[path content]
            {"/transactions" (world/entry "a\u0000b" "outro" "saida" 1
                                          world/today)
             "/recurring"    (world/recurring "a\u0000b" 1 1)}]
      (is (= [422 ["description"]]
             (world/refused-fields me :post path content))))
    (is (= 422 (world/status me
                             :post
                             "/transactions"
                             (assoc (world/entry "x" "outro" "saida" 1
                                                 world/today)
                                    :note "a\u0000b"))))
    (is (= 422 (world/status me :post "/categories" {:label "a\u0000b"})))
    (is (= 422 (world/status me
                             :post
                             "/categories"
                             {:label "a" :icon "\u0000"})))))

(deftest ^:integration a-repeated-request-creates-once
  (let [market (world/entry "Mercado" "outro" "saida" 10000 world/today)]
    (doseq [[path content] {"/transactions"      market
                            "/installment-plans" (assoc market
                                                        :installments 3)}]
      (let [me          (world/somebody)
            request-key (world/new-key)
            start       (world/once me path request-key content)
            again       (world/once me path request-key content)
            changed     (assoc content :description "Outra coisa")]
        (is (= [201 201] (map :status [start again])))
        (is (= (testing/data start) (testing/data again)))
        (is (= 1 (world/count-of me "2026-04")))
        (is (= [409 "already_sent"]
               (testing/refusal (world/once me path request-key changed))))
        (is (= 201 (:status (world/once me path (world/new-key) changed))))
        (is (= 201 (:status (world/once (world/somebody)
                                        path
                                        request-key
                                        changed))))
        (is (= 400 (:status (world/once me path "x" changed))))
        (is (= 2 (world/count-of me "2026-04")))))))

(deftest ^:integration a-repeated-request-after-the-month-is-closed
  (let [me          (world/somebody)
        request-key (world/new-key)
        ask         #(:status (world/once me
                                          "/transactions"
                                          request-key
                                          (world/entry "Mercado"
                                                       "outro"
                                                       "saida"
                                                       10000
                                                       world/today)))]
    (is (= 201 (ask)))
    (is (= 204 (world/close me "2026-04")))
    (is (= 201 (ask)))
    (is (= 1 (world/count-of me "2026-04")))))

(deftest ^:integration several-entries-are-recorded-once
  (let [me          (world/somebody)
        path        "/transactions/batch"
        request-key (world/new-key)
        coffee      (world/entry "Café" "alimentacao" "saida" 500 world/today)
        batch       {:entries [coffee
                               coffee
                               (world/entry "Maio" "outro" "saida" 1
                                            "2026-05-01")]}]
    (is (= 204 (:status (world/once me path request-key batch))))
    (is (= 204 (:status (world/once me path request-key batch))))
    (is (= 2 (world/count-of me "2026-04")))
    (is (= 1 (world/count-of me "2026-05")))
    (is (= 409 (:status (world/once me
                                    path
                                    request-key
                                    {:entries [coffee]}))))
    (is (= 204 (:status (world/once (world/somebody) path request-key batch))))
    (is (= 204 (world/status me :post path batch)))
    (is (= 4 (world/count-of me "2026-04")))))

(deftest ^:integration several-entries-are-recorded-together-or-not-at-all
  (let [me    (world/somebody)
        path  "/transactions/batch"
        one   (world/entry "Café" "outro" "saida" 500 world/today)
        other (world/entry "x" "outro" "saida" 1 world/today)]
    (world/record me (assoc other :date "2026-03-01"))
    (is (= 204 (world/close me "2026-03")))
    (doseq [[entries wanted]
            [[[] 422]
             [[one (assoc other :description "")] 422]
             [[one (assoc other :date "2026-03-31")] 409]
             [[one (assoc other :category unknown-category)] 422]]]
      (is (= wanted (world/status me :post path {:entries entries})))
      (is (= 0 (world/count-of me "2026-04"))))
    (is (= 400 (:status (world/once me path "x" {:entries [one]}))))
    (is (= 400 (world/status me :post path {:nope 1})))))

(deftest ^:integration a-removed-entry-comes-back
  (let [me (world/somebody)]
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry "Notebook" "outro" "saida" 30000
                                      world/today)
                         :installments 3))
    (let [before  (world/month me "2026-04")
          path    (first (world/paths-of me "2026-04"))
          restore #(world/status % :post (str path "/restore"))]
      (is (= 404 (restore me)))
      (is (= 204 (world/status me :delete path)))
      (is (= 0 (world/count-of me "2026-04")))
      (is (= 404 (restore (world/somebody))))
      (is (= 204 (restore me)))
      (is (= before (world/month me "2026-04"))
          "it has its place in the plan again")
      (is (= 404 (restore me))))))

(deftest ^:integration a-removed-entry-does-not-come-back-to-what-changed
  (doseq [[happen wanted]
          [[#(world/close % "2026-04") 409]
           [#(world/apply-in % "/recurring" "2026-04") 409]
           [#(world/status % :delete "/transactions") 404]]]
    (let [me (world/somebody)]
      (world/create me "/recurring" (world/recurring "Internet" 100 5))
      (is (= 1 (world/apply-in me "/recurring" "2026-04")))
      (let [path (first (world/paths-of me "2026-04"))]
        (world/purchase me)
        (is (= 204 (world/status me :delete path)))
        (is (contains? #{204 1} (happen me)))
        (is (= wanted (world/status me :post (str path "/restore"))))))))

(deftest ^:integration several-entries-change-at-once
  (let [me (world/somebody)]
    (doseq [description ["a" "b" "c"]]
      (world/record me (world/entry description "outro" "saida" 100
                                    world/today)))
    (let [before (world/month me "2026-04")
          every  (world/ids-of me "2026-04")
          chosen (conj (vec (take 2 every)) (first every))
          act    #(world/status me :post (str "/transactions/" %1) %2)]
      (is (= 204 (act "category" {:ids chosen :category "lazer"})))
      (is (= 2 (count (:transactions
                       (world/month me "2026-04&category=lazer")))))
      (is (= 204 (act "category" {:ids every :category "outro"})))
      (is (= 204 (act "delete" {:ids chosen})))
      (is (= (drop 2 every) (world/ids-of me "2026-04")))
      (is (= 204 (act "restore" {:ids chosen})))
      (is (= before (world/month me "2026-04"))))))

(deftest ^:integration several-entries-change-together-or-not-at-all
  (let [me     (world/somebody)
        _      (world/purchase me)
        mine   (world/ids-of me "2026-04")
        before (world/month me "2026-04")]
    (doseq [[action fields] {"category" {:category "lazer"}
                             "delete"   {}
                             "restore"  {}}]
      (let [act #(world/status %1
                               :post
                               (str "/transactions/" action)
                               (assoc fields :ids %2))]
        (is (= 404 (act me (into [world/unknown-id] mine))))
        (is (= 422 (act me [])))
        (is (= 404 (act (world/somebody) mine)))))
    (is (= 422 (world/status me :post "/transactions/category" {:ids mine})))
    (is (= before (world/month me "2026-04")))
    (is (= 204 (world/close me "2026-04")))
    (is (= 409 (world/status me :post "/transactions/delete" {:ids mine})))
    (is (= 409 (world/status me
                             :post
                             "/transactions/category"
                             {:ids mine :category "lazer"})))))

(deftest ^:integration a-search-looks-in-every-month
  (let [me (world/somebody)]
    (doseq [day ["2025-01-10" "2026-03-10" "2026-04-10"]]
      (world/record me (world/entry "Farmácia" "saude" "saida" 1000 day))
      (world/record me (world/entry "Mercado" "mercado" "saida" 5000 day)))
    (is (= 204 (world/close me "2025-01")))
    (is (= 204 (world/import-files
                me
                [["antigo.csv"
                  "Data;Descrição;Valor\n10/04/2024;Farmácia;-1,00\n"]])))
    (let [search #(world/fetch %1 (str "/transactions/search?" %2))
          found  (search me "search=farmacia")]
      (is (= 3 (:count found)) "an imported file is in no month")
      (is (= -3000 (get-in found [:summary :balance_cents])))
      (is (= ["2026-04-10" "2026-03-10" "2025-01-10"]
             (map :date (:transactions found))))
      (is (= 2 (:count (search me "category=mercado&from=2026-01-01"))))
      (is (= [] (:transactions (search me "search=nada"))))
      (is (= 400 (world/status me :get "/transactions/search?direction=x")))
      (is (= 0 (:count (search (world/somebody) "search=farmacia")))))))

(deftest ^:integration the-changes-since-the-month-before
  (let [me (world/somebody)]
    (doseq [[day amount] {"2026-03-10" 1000
                          "2026-03-20" 7000
                          "2026-04-10" 2500}]
      (world/record me (world/entry "Feira" "mercado" "saida" amount day)))
    (let [found (world/fetch me "/months/2026-04/changes")]
      (is (= "2026-03" (:previous_month found)))
      (is (= world/today (:until found)))
      (is (= 1500 (get-in found [:expense :difference_cents])))
      (is (= [2500] (map :total_cents (:categories found)))))
    (is (= 404 (world/status me :get "/months/x/changes")))))

(deftest ^:integration a-closed-month-never-changes
  (let [me  (world/somebody)
        one (world/entry "x" "outro" "saida" 1 world/today)]
    (is (= 409 (world/close me "2026-04")))
    (world/record me (world/entry "Salário" "outro" "entrada" 5000
                                  "2026-04-01"))
    (world/record me (world/entry "Maio" "outro" "saida" 1 "2026-05-01"))
    (world/create me "/recurring" (world/recurring "Aluguel" 1 5))
    (is (= 204 (world/close me "2026-04")))
    (let [april    (world/month me "2026-04")
          [salary] (world/paths-of me "2026-04")
          [may]    (world/paths-of me "2026-05")
          archives (:archives (world/fetch me "/archives"))]
      (is (= [true 1] ((juxt :closed :count) april)))
      (is (= 1 (count archives)))
      (doseq [request
              [[:post "/months/2026-04/close"]
               [:post "/transactions" one]
               [:put salary (assoc one :date "2026-05-01")]
               [:put may one]
               [:delete salary]
               [:post "/recurring/apply?month=2026-04"]
               [:post "/installment-plans" (assoc one
                                                  :amount_cents 100
                                                  :date "2026-03-10"
                                                  :installments 3)]
               [:delete (str "/archives/" (:id (first archives)))]]]
        (is (= 409 (apply world/status me request)) (pr-str request)))
      (is (= 204 (world/status me :delete "/transactions")))
      (is (= 1 (world/count-of me "2026-04")))
      (is (= 0 (world/count-of me "2026-05")))
      (is (= 204 (world/reopen me "2026-04")))
      (is (= 404 (world/reopen me "2026-04")))
      (is (false? (:closed (world/month me "2026-04"))))
      (is (= 204 (world/status me :delete salary))))))
