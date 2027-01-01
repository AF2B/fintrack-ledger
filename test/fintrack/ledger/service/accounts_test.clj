(ns fintrack.ledger.service.accounts-test
  (:require
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world]))

(use-fixtures :once world/with-service)

(defn- named
  [account-name initial]
  {:name account-name :initial_cents initial})

(defn- move
  "Sends a transfer and returns the status of the answer."
  [person one]
  (world/status person :post "/transfers" one))

(defn- transfer-at
  "Returns the address of a transfer, by its place in the list."
  [person place]
  (str "/transfers/" (:id (nth (world/fetch person "/transfers") place))))

(defn- statements-of
  [person account]
  (world/fetch person (str "/accounts/" account "/statements")))

(defn- upcoming
  [person]
  (world/fetch person "/transactions/upcoming"))

(defn- create-card
  [person & card]
  (world/create person "/accounts" (apply world/card card)))

(deftest ^:integration accounts-have-their-own-balance
  (let [me     (world/somebody)
        bank   (world/account me " Banco " 100000)
        wallet (world/account me "Carteira" -500)]
    (doseq [one [(world/entry-in bank "entrada" 5000 world/today)
                 (world/entry-in bank "saida" 2000 world/today)
                 (world/entry-in bank "saida" 70000 world/tomorrow)
                 (world/entry "x" "outro" "saida" 9 world/today)]]
      (world/record me one))
    (is (= {"Banco" 103000 "Carteira" -500} (world/balances me)))
    (let [before (world/month me "2026-04")]
      (is (= 204 (move me (world/transfer bank wallet 3000 world/today))))
      (is (= 204 (move me (world/transfer bank wallet 1 world/tomorrow))))
      (is (= {"Banco" 100000 "Carteira" 2500} (world/balances me)))
      (is (= (:summary before) (:summary (world/month me "2026-04")))))
    (is (= 3 (count (:transactions
                     (world/month me (str "2026-04&account=" bank))))))
    (is (= ["x"] (map :description
                      (:transactions (world/month me "2026-04&account=none")))))
    (is (= 400 (world/status me :get "/transactions?month=2026-04&account=x")))
    (is (= {} (world/balances (world/somebody))))
    (is (= world/tomorrow (:date (first (world/fetch me "/transfers")))))
    (let [older (transfer-at me 1)]
      (is (= 404 (world/status (world/somebody) :delete older)))
      (is (= 204 (world/status me :delete older)))
      (is (= {"Banco" 103000 "Carteira" -500} (world/balances me))))))

(deftest ^:integration accounts-have-different-names
  (let [me   (world/somebody)
        bank (world/account me "Banco" 0)
        path (str "/accounts/" bank)]
    (world/account me "Carteira" 0)
    (is (= 409 (world/status me :post "/accounts" (named "BANCO" 0))))
    (is (= 409 (world/status me :put path (named "carteira" 0))))
    (is (= 422 (world/status me :put path (named "" 0))))
    (is (= 204 (world/status me :put path (named "Banco novo" 7))))
    (is (= 404 (world/status (world/somebody) :put path (named "BANCO" 0))))
    (is (= {"Banco novo" 7 "Carteira" 0} (world/balances me)))
    (world/record me (world/entry-in bank "entrada" 1 world/today))
    (is (= 204 (world/status me :delete path)))
    (is (= 404 (world/status me :delete path)))
    (is (= {"Banco novo" 8 "Carteira" 0} (world/balances me)))
    (is (= 201 (world/status me :post "/accounts" (named "Banco novo" 0))))))

(deftest ^:integration an-account-follows-its-entry
  (let [me      (world/somebody)
        bank    (world/account me "Banco" 0)
        balance #(get (world/balances me) "Banco")]
    (world/create me
                  "/recurring"
                  (assoc (world/recurring "Aluguel" 1000 1) :account bank))
    (is (= 1 (world/apply-in me "/recurring" "2026-04")))
    (is (= 201 (world/status me
                             :post
                             "/installment-plans"
                             (assoc (world/entry-in bank "saida" 300
                                                    world/today)
                                    :installments 3))))
    (is (= 204 (world/status me
                             :post
                             "/transactions/batch"
                             {:entries [(world/entry-in bank "entrada" 50
                                                        world/today)]})))
    (is (= -1050 (balance)))
    (let [every (world/ids-of me "2026-04")]
      (doseq [[action fields wanted] [["delete" {} 0]
                                      ["restore" {} -1050]
                                      ["account" {} 0]
                                      ["account" {:account bank} -1050]]]
        (is (= 204 (world/status me
                                 :post
                                 (str "/transactions/" action)
                                 (assoc fields :ids every))))
        (is (= wanted (balance)) action)))))

(deftest ^:integration accounts-of-somebody-else-are-refused
  (let [me     (world/somebody)
        mine   (world/account me "Banco" 0)
        theirs (world/account (world/somebody) "Banco" 0)
        _      (world/purchase me)
        every  (world/ids-of me "2026-04")]
    (doseq [[path body]
            [["/transactions" (world/entry-in theirs "saida" 1 world/today)]
             ["/recurring" (assoc (world/recurring "Aluguel" 1 1)
                                  :account theirs)]
             ["/transactions/batch" {:entries [(world/entry-in theirs "saida" 1
                                                               world/today)]}]
             ["/transactions/account" {:ids every :account theirs}]
             ["/transfers" (world/transfer mine theirs 1 world/today)]
             ["/transfers" (world/transfer mine mine 1 world/today)]]]
      (is (= 422 (world/status me :post path body)) path))
    (is (= 1 (world/count-of me "2026-04")))
    (is (= [] (world/fetch me "/transfers")))))

(deftest ^:integration a-transfer-is-sent-once-and-respects-a-closed-month
  (let [me          (world/somebody)
        bank        (world/account me "Banco" 0)
        wallet      (world/account me "Carteira" 0)
        request-key (world/new-key)
        sent        #(:status (world/once me
                                          "/transfers"
                                          request-key
                                          (world/transfer bank wallet %
                                                          world/today)))]
    (is (= 204 (sent 5)))
    (is (= 409 (sent 6)))
    (world/purchase me)
    (is (= 204 (world/close me "2026-04")))
    (is (= 204 (sent 5)))
    (is (= 409 (move me (world/transfer bank wallet 5 world/today))))
    (is (= 409 (world/status me :delete (transfer-at me 0))))
    (is (= {"Banco" -5 "Carteira" 5} (world/balances me)))))

(deftest ^:integration a-transfer-is-corrected
  (let [me      (world/somebody)
        bank    (world/account me "Banco" 1000)
        wallet  (world/account me "Carteira" 0)
        savings (world/account me "Poupança" 0)
        _       (move me (world/transfer bank wallet 300 world/today))
        path    (transfer-at me 0)
        change  #(world/status me :put path %)
        saved   {"Banco" 800 "Carteira" 0 "Poupança" 200}]
    (is (= 204 (change (world/transfer bank savings 200 world/today))))
    (is (= saved (world/balances me)))
    (is (= 422 (change (world/transfer bank bank 200 world/today))))
    (is (= 422 (change (world/transfer bank world/unknown-id 200 world/today))))
    (is (= 404 (world/status me
                             :put
                             (str "/transfers/" world/unknown-id)
                             (world/transfer bank savings 1 world/today))))
    (is (= 404 (world/status (world/somebody)
                             :put
                             path
                             (world/transfer bank savings 1 world/today))))
    (world/record me (world/entry "x" "outro" "saida" 1 "2026-03-10"))
    (is (= 204 (world/close me "2026-03")))
    (is (= 409 (change (world/transfer bank savings 200 "2026-03-10"))))
    (world/purchase me)
    (is (= 204 (world/close me "2026-04")))
    (is (= 409 (change (world/transfer bank savings 200 "2026-05-10"))))
    (is (= saved (world/balances me)))))

(deftest ^:integration a-card-has-statements
  (let [me   (world/somebody)
        card (create-card me "Cartão" 10 17)
        bank (world/account me "Banco" 0)
        path (str "/accounts/" card "/statements")]
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry-in card "saida" 900 "2026-04-09")
                         :installments 3))
    (world/record me (world/entry-in card "saida" 50 "2026-04-10"))
    (world/record me (world/entry-in bank "saida" 7 world/today))
    (is (= card (get-in (world/fetch me "/installment-plans")
                        [:plans 0 :account])))
    (let [[_ closed open :as statements] (statements-of me card)]
      (is (= [0 300 350 300 0 0] (map :amount_cents statements)))
      (is (true? (:closed closed)))
      (is (= ["2026-05-10" "2026-05-17"] ((juxt :closes_on :due_on) open))))
    (let [inside (world/fetch me (str path "/2026-05-10"))]
      (is (= 2 (:count inside)))
      (is (= -350 (get-in inside [:summary :balance_cents]))))
    (is (= 404 (world/status me :get (str path "/2026-05-11"))))
    (is (= 404 (world/status me :get (str path "/x"))))
    (is (= 404 (world/status me
                             :get
                             (str "/accounts/" bank "/statements/2026-05-10"))))
    (is (= 404 (world/status (world/somebody) :get (str path "/2026-05-10"))))
    (is (= 404 (world/status (world/somebody) :get path)))
    (is (= 204 (move me (dissoc (world/transfer bank card 120 world/today)
                                :note))))
    (is (= 180 (:remaining_cents (second (statements-of me card)))))
    (is (= [] (statements-of me bank)))
    (is (= 422 (world/status me :post "/accounts" (world/card "x" 32 0))))
    (is (= 204 (world/status me
                             :put
                             (str "/accounts/" card)
                             (named "Conta" 0))))
    (is (= [] (statements-of me card)))))

(deftest ^:integration a-person-pays-the-statement-and-not-the-purchases
  (let [me   (world/somebody)
        card (create-card me "Cartão" 10 17)
        bank (world/account me "Banco" 0)]
    (create-card me "Vence depois" 10 28)
    (world/record me (world/entry-in card "saida" 300 "2026-04-05"))
    (world/record me (world/entry-in card "saida" 50 "2026-04-16"))
    (world/record me (world/entry-in bank "saida" 7 "2026-04-16"))
    (let [{:keys [expenses statements]} (upcoming me)]
      (is (= 1 (count expenses)) "only the one of the bank")
      (is (= [[card "Cartão" "2026-04-17" 300]]
             (map (juxt :account :name :due_on :remaining_cents) statements))))
    (is (= 204 (move me (world/transfer bank card 300 world/today))))
    (is (= [] (:statements (upcoming me))))))

(deftest ^:integration an-overdue-statement-stays-until-it-is-paid
  (let [me   (world/somebody)
        card (create-card me "Cartão" 5 12)
        bank (world/account me "Banco" 0)]
    (world/record me (world/entry-in card "saida" 300 "2026-04-01"))
    (world/record me (world/entry-in card "saida" 50 "2026-04-17"))
    (let [{:keys [expenses statements]} (upcoming me)]
      (is (= [["2026-04-12" true]] (map (juxt :due_on :overdue) statements)))
      (is (= [] expenses)))
    (is (= 204 (move me (world/transfer bank card 300 world/today))))
    (is (= [] (:statements (upcoming me))))
    (is (= 204 (world/status me :delete (str "/accounts/" card))))
    (is (= 1 (count (:expenses (upcoming me))))
        "nobody pays the statement of a removed card")))

(deftest ^:integration a-scheduled-payment-is-not-asked-for-again
  (let [me   (world/somebody)
        card (create-card me "Cartão" 10 17)
        bank (world/account me "Banco" 1000)]
    (world/record me (world/entry-in card "saida" 300 "2026-04-05"))
    (move me (world/transfer bank card 200 world/tomorrow))
    (move me (world/transfer card bank 70 world/tomorrow))
    (is (= [100 200]
           ((juxt :remaining_cents :scheduled_cents)
            (second (statements-of me card)))))
    (is (= {"Banco" 1000 "Cartão" -300} (world/balances me))
        "nothing has moved yet")
    (move me (world/transfer bank card 100 world/tomorrow))
    (is (= [] (:statements (upcoming me))))))

(deftest ^:integration what-is-owed-from-before-the-list-is-still-asked-for
  (let [me   (world/somebody)
        card (create-card me "Cartão" 10 17)
        bank (world/account me "Banco" 1000)]
    (world/record me (world/entry-in card "saida" 70 "2026-01-05"))
    (world/record me (world/entry-in card "saida" 300 "2026-04-05"))
    (is (= [[0 0 70 70] [300 300 0 300]]
           (map (juxt :amount_cents
                      :remaining_cents
                      :carried_cents
                      :payable_cents)
                (take 2 (statements-of me card)))))
    (is (= [["2026-03-17" 70] ["2026-04-17" 300]]
           (map (juxt :due_on :remaining_cents) (:statements (upcoming me)))))
    (move me (world/transfer bank card 70 world/today))
    (is (= [300] (map :remaining_cents (:statements (upcoming me)))))))

(deftest ^:integration a-debt-from-before-the-card-was-registered
  (let [me   (world/somebody)
        card (world/create me
                           "/accounts"
                           (assoc (world/card "Cartão" 10 17)
                                  :initial_cents -500))]
    (is (= [0 500] ((juxt :remaining_cents :carried_cents)
                    (first (statements-of me card))))
        "it is still told")
    (is (= [] (:statements (upcoming me))) "it is not overdue")
    (world/record me (world/entry-in card "saida" 300 "2026-04-05"))
    (is (= [300] (map :remaining_cents (:statements (upcoming me))))
        "a purchase has a due day")))
