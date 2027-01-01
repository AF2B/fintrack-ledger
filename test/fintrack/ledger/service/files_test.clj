(ns fintrack.ledger.service.files-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.category :as category]
   [fintrack.ledger.service.world :as world]
   [fintrack.service.testing :as testing])
  (:import
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(use-fixtures :once world/with-service)

(def ^:private megabyte (* 1024 1024))

(def ^:private cleaning (world/entry "x" "outro" "saida" 1 world/today))

(defn- history
  [person]
  (world/fetch person "/archives"))

(defn- month-file
  [person month]
  (world/file-at person (str "/months/" month "/export")))

(defn- review
  "Returns the answer of a review."
  [person files]
  (testing/send-files person "/transactions/review" files))

(defn- first-line
  "Returns the status of an answer and the first line that it refuses."
  [reply]
  [(:status reply) (first (:lines (testing/data reply)))])

(deftest ^:integration an-exported-month-can-be-imported
  (let [me     (world/somebody)
        violin (world/category me "Violão")
        _      (world/record me (world/entry "Ração" violin "saida" 12345
                                             "2026-04-10"))
        file   (month-file me "2026-04")]
    (is (= 204 (world/import-files me [["a.xlsx" file] ["b.xlsx" file]])))
    (is (= 204 (world/import-files me [["a.xlsx" file]])))
    (let [[one :as archives] (:archives (history me))]
      (is (= ["importacao" "importacao"] (map :origin archives)))
      (is (= -12345 (get-in one [:summary :balance_cents])))
      (is (= 1 (world/count-of me "2026-04")) "an import is only history")
      (is (= 204 (world/status me :delete (str "/archives/" (:id one))))))
    (is (= 1 (count (:archives (history me)))))
    (is (pos? (alength (world/file-at me "/archives/export"))))
    (is (= "Ração"
           (:description (first (world/fetch me "/archives/transactions")))))))

(deftest ^:integration imported-entries-go-to-the-account-of-the-file
  (let [me     (world/somebody)
        bank   (world/account me "Banco" 10000)
        file   [["casa.csv"
                 (str "Data;Descrição;Valor;Conta\n"
                      "10/04/2026;Mercado;-25,00;banco\n"
                      "11/04/2026;Feira;-1,00;Nubank\n")]]
        wanted #{[bank ""] [nil "Conta no arquivo: Nubank"]}
        placed #(into #{} (map (juxt :account :note)) %)
        found  (:entries (testing/data (review me file)))]
    (is (= wanted (placed found)))
    (is (= {"Banco" 10000} (world/balances me)) "a review records nothing")
    (is (= [nil {:name "Nubank" :note ""}] (map :unknown_account found)))
    (is (nil? (get-in (testing/data (review (world/somebody) file))
                      [:entries 0 :account])))
    (is (= 204 (world/import-files me file)))
    (is (= 204 (world/import-files me file)))
    (is (= {"Banco" 7500} (world/balances me)) "the second replaces the first")
    (is (= wanted (placed (world/fetch me "/archives/transactions"))))))

(deftest ^:integration files-are-imported-together-or-not-at-all
  (let [me       (world/somebody)
        _        (world/record me cleaning)
        file     (month-file me "2026-04")
        imports  #(testing/send-files me "/archives" %)
        refusal  #(let [[status line] (first-line (imports %))]
                    [status (:file line)])
        archived #(count (:archives (history me)))]
    (is (= [422 "bad.xlsx"] (refusal [["good.xlsx" file] ["bad.xlsx" "x"]])))
    (is (= 0 (archived)))
    (is (= 204 (world/close me "2026-04")))
    (is (= 409 (:status (imports [["good.xlsx" file] ["2026-04.xlsx" file]]))))
    (is (= 1 (archived)))
    (is (= 422 (:status (imports []))))
    (is (= [422 "a.xlsx"] (refusal [["a.xlsx" file] ["other/a.xlsx" file]]))
        "one would replace the other")
    (is (= 1 (archived)))))

(deftest ^:integration closed-months-are-compared
  (let [me (world/somebody)]
    (world/record me (world/entry "a" "outro" "entrada" 5000 "2026-03-01"))
    (world/record me (world/entry "b" "outro" "saida" 2000 "2026-04-01"))
    (is (= 204 (world/close me "2026-03")))
    (is (= 204 (world/close me "2026-04")))
    (let [{:keys [archives months]} (history me)

          [one] archives]
      (is (= ["2026-03.xlsx" "fechamento"] ((juxt :name :origin) one)))
      (is (= 5000 (get-in one [:summary :balance_cents])))
      (is (= 3000 (:accumulated_cents (second months)))))
    (is (= [] (:archives (history (world/somebody)))))
    (is (= 204 (world/status me :delete "/archives")))
    (is (= [] (:archives (history me))))
    (is (= 0 (world/count-of me "2026-04")))))

(deftest ^:integration a-reviewed-file-records-nothing
  (let [me        (world/somebody)
        statement [["banco.csv"
                    (str "Data;Descrição;Valor\n"
                         "10/04/2026;UBER *TRIP 8842;-25,00\n"
                         "11/04/2026;COMPRA HORTIFRUTI;-90,00\n"
                         "12/04/2026;PIX JOANA;-10,00\n"
                         "01/03/2026;Aluguel;-1.500,00\n")]]]
    (world/record me (world/entry "Feira" "mercado" "saida" 9000 "2026-04-11"))
    (world/record me (world/entry "Pix Joana" "lazer" "saida" 1 "2026-04-01"))
    (world/record me (assoc cleaning :date "2026-03-01"))
    (is (= 204 (world/close me "2026-03")))
    (is (= [["Aluguel" "moradia" nil true]
            ["UBER *TRIP 8842" "transporte" nil false]
            ["COMPRA HORTIFRUTI" "mercado" "Feira" false]
            ["PIX JOANA" "lazer" nil false]]
           (map (juxt :description :category :repeats :closed)
                (:entries (testing/data (review me statement))))))
    (is (= 2 (world/count-of me "2026-04")))
    (is (= 1 (world/count-of me "2026-03")))
    (is (nil? (get-in (testing/data (review (world/somebody) statement))
                      [:entries 2 :repeats])))))

(deftest ^:integration a-review-refuses-what-nobody-can-review
  (let [me      (world/somebody)
        refuses #(first-line (review me %))]
    (is (= 422 (first (refuses []))))
    (is (= 422 (first (refuses [["a.csv" "x"]]))))
    (let [lines         (str/join (repeat 5001 "10/04/2026;-1,00\n"))
          [status line] (refuses [["longo.csv" (str "Data;Valor\n" lines)]])]
      (is (= 422 status))
      (is (= "longo.csv" (:file line)))
      (is (str/includes? (:column line) "5.000") "it tells the limit"))))

(deftest ^:integration a-review-knows-an-account-that-was-created-again
  ;; The file only has the name of the account, which is now of another one.
  (let [me   (world/somebody)
        bank (world/account me "Banco" 0)]
    (world/record me (assoc (world/entry "Feira" "mercado" "saida" 9000
                                         "2026-04-11")
                            :account bank))
    (is (= 204 (world/status me :delete (str "/accounts/" bank))))
    (world/account me "banco" 0)
    (let [found (review me [["abril.xlsx" (month-file me "2026-04")]])]
      (is (= "Feira" (get-in (testing/data found) [:entries 0 :repeats]))))))

(deftest ^:integration categories-of-a-person
  (let [me         (world/somebody)
        path       "/categories"
        categories #(world/fetch me path)
        _          (is (= (count category/builtins) (count (categories))))
        violin     (world/category me "Violão")
        strings    (assoc cleaning :category violin)]
    (is (= 409 (world/status me :post path {:label "violão"})))
    (is (= 409 (world/status me :post path {:label "Lazer"})))
    (is (= 422 (world/status me :post path {:label " "})))
    (world/record me strings)
    (is (= 422 (world/status (world/somebody) :post "/transactions" strings)))
    (is (= 404 (world/status me :delete "/categories/moradia")))
    (is (= 204 (world/status me :delete (str "/categories/" violin))))
    (is (= 404 (world/status me :delete (str "/categories/" violin))))
    (is (= [violin "Violão" true]
           ((juxt :id :label :removed) (last (categories)))))
    (is (= 1 (world/count-of me "2026-04")))
    (is (not= violin (world/category me "Violão")) "it is another category")))

(deftest ^:integration a-category-is-suggested
  (let [suggested #((juxt :category :direction)
                    (world/fetch %1
                                 (str "/categories/suggestion?description="
                                      %2)))
        me        (world/somebody)]
    (is (= ["transporte" "saida"] (suggested me "Uber%20centro")))
    (is (= ["salario" "entrada"] (suggested me "Sal%C3%A1rio")))
    (is (= [nil nil] (suggested me "Zzz")))
    (is (= [nil nil] (suggested me "")))
    (world/record me (assoc cleaning :description "Zzz 12" :category "lazer"))
    (is (= ["lazer" "saida"] (suggested me "zzz%2099")))
    (is (= [nil nil] (suggested (world/somebody) "zzz"))
        "what a person did is only theirs")))

(defn- busy-person
  "Returns somebody who has some of everything."
  []
  (let [me     (world/somebody)
        violin (world/category me "Violão")
        old    (world/category me "Velha")
        bank   (world/account me "Banco" 100)
        wallet (world/account me "Carteira" 0)]
    (world/status me :delete (str "/categories/" old))
    (world/record me (world/entry "Ração" violin "saida" 12345 "2026-03-10"))
    (world/create me "/recurring" (world/recurring "Aluguel" 150000 5))
    (world/apply-in me "/recurring" "2026-03")
    (world/create me "/accounts" (world/card "Cartão" 25 5))
    (world/record me (world/entry-in bank "saida" 7 "2026-04-02"))
    (world/status me
                  :post
                  "/transfers"
                  (world/transfer bank wallet 50 world/today))
    (world/status me :delete (str "/accounts/" wallet))
    (world/close me "2026-03")
    (world/status me
                  :post
                  "/installment-plans"
                  (assoc (world/entry "Notebook" "outro" "saida" 30000
                                      "2026-04-10")
                         :installments 3))
    (world/import-files me [["a.xlsx" (month-file me "2026-03")]])
    me))

(deftest ^:integration a-backup-brings-everything-back
  (let [me     (busy-person)
        backup (world/file-at me "/backup")
        other  (world/somebody)
        _      (world/record other (assoc cleaning :date "2026-03-10"))
        before (world/file-at other "/backup")
        kept?  #(Arrays/equals ^bytes % (world/file-at other "/backup"))]
    (is (= 204 (world/status other :put "/backup?dry_run=true" backup)))
    (is (kept? before))
    (is (= 204 (world/status other :put "/backup" backup)))
    (is (kept? backup))
    (is (= {"Banco" 43 "Carteira" 50 "Cartão" 0} (world/balances other)))
    (is (= 1 (world/apply-in other "/recurring" "2026-04")))
    (is (= (history me) (history other)))))

(deftest ^:integration a-refused-backup-changes-nothing
  (let [me     (world/somebody)
        _      (world/record me cleaning)
        backup (world/fetch me "/backup")]
    (is (= 422 (world/status me
                             :put
                             "/backup"
                             (update backup :transactions #(into % %)))))
    (is (= 400 (world/status me :put "/backup" {:x 1})))
    (is (= 1 (world/count-of me "2026-04")))))

(defn- empty-backup
  "Returns an empty object with so many bytes."
  ^bytes [size]
  (let [content (byte-array size (byte 32))]
    (aset-byte content 0 (byte 123))
    (aset-byte content (dec size) (byte 125))
    content))

(deftest ^:integration a-backup-may-be-larger-than-any-other-file
  ;; The receipts alone may take 27 MB of it, and the entries come on top.
  (let [me   (world/somebody)
        sent #(world/status me :put "/backup" (empty-backup %))]
    (is (= 204 (sent (inc (* 32 megabyte)))))
    (is (= 413 (sent (inc (* 64 megabyte)))))))
