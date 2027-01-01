(ns fintrack.ledger.review-test
  (:require
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.category :as builtin]
   [fintrack.ledger.category :as category]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.review :as review]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.suggestion :as suggestion]
   [fintrack.money :as money]))

(def ^:private april "2026-04-10")
(def ^:private may "2026-05-02")

;; Entries that a file repeats

(defn- repeats-of
  [entries stored]
  (map :repeats (review/review-files [entries] stored [])))

(deftest each-line-repeats-one-entry-at-most
  (let [coffee (sample/spent "Café" "outro" 500 april)
        book   (sample/spent "Livro" "outro" 700 may)
        stored [(sample/recorded coffee)
                (sample/recorded
                 (sample/spent "Feira do sábado" "outro" 9000 april))
                (assoc (sample/recorded
                        (sample/spent "Aluguel" "outro" 100 may))
                       :archived? true)]
        found  (review/review-files
                [[book
                  (sample/spent "Outro café" "outro" 500 april)
                  (sample/spent "CAFE 123" "outro" 500 april)
                  (sample/spent "COMPRA HORTIFRUTI" "outro" 9000 april)
                  (sample/spent "Café" "outro" 501 april)]
                 (cons book (repeat 3 coffee))]
                stored
                [])]
    (is (= [;; The only stored one is the line below.
            ["Outro café" nil false]
            ["CAFE 123" "Café" false]
            ["COMPRA HORTIFRUTI" "Feira do sábado" false]
            ["Café" nil false]
            ["Café" "Café" false]
            ;; This one came in the first file.
            ["Café" "Outro café" false]
            ["Café" nil false]
            ["Livro" nil true]
            ["Livro" "Livro" true]]
           (map (juxt :description :repeats :closed?) found)))))

(deftest income-is-not-an-expense
  (is (= [nil]
         (repeats-of [(sample/earned "Loja" "outro" 500 april)]
                     [(sample/recorded
                       (sample/spent "Loja" "outro" 500 april))]))))

(deftest entries-of-different-accounts-are-not-the-same
  (let [bought #(entry/in-account (sample/spent "Mercado" "mercado" 5000 april)
                                  (some-> % sample/id))]
    (are [of-file of-ledger found]
         (= [found]
            (repeats-of [(bought of-file)]
                        [(sample/recorded (bought of-ledger))]))
      1   1   "Mercado"
      2   1   nil
      nil 1   "Mercado"
      2   nil "Mercado")))

(deftest the-bank-records-later-a-purchase-with-a-coupon
  (let [fair   (fn [day has-coupon?]
                 (assoc (sample/recorded
                         (sample/spent (str "Feira " day) "outro" 9000 day))
                        :has-coupon? has-coupon?))
        stored [(fair "2026-04-30" true)
                (fair "2026-05-01" true)
                (fair "2026-05-08" false)]]
    (are [days found]
         (= found
            (repeats-of (for [day days]
                          (sample/spent "COMPRA CARTAO" "outro" 9000 day))
                        stored))
      ["2026-05-02"]              ["Feira 2026-05-01"]
      ["2026-05-02" "2026-05-03"] ["Feira 2026-05-01" "Feira 2026-04-30"]
      ["2026-05-05"]              [nil]
      ["2026-05-09"]              [nil])))

(check/defspec a-file-that-was-imported-is-all-repeated sample/tries
  (prop/for-all
   [entries (gen/vector (gen/fmap (fn [[description amount]]
                                    (sample/spent description
                                                  "outro"
                                                  amount
                                                  april))
                                  (gen/tuple (gen/elements
                                              ["Café" "CAFE 2" "Feira"])
                                             (gen/choose 1 4)))
                        0
                        30)]
    (let [alone (review/review-files [entries] [] [])]
      (and (= (money/total (map :amount-cents entries))
              (money/total (map :amount-cents alone)))
          ;; A file never repeats itself.
           (every? (comp nil? :repeats) alone)
           (every? some?
                   (repeats-of entries (map sample/recorded entries)))))))

;; Suggestions

(deftest usual-words
  (let [unlearned (suggestion/learn [] (category/all []))]
    (are [description direction code]
         (= code (suggestion/suggest unlearned direction description))
      "UBER *TRIP 8842" :expense "transporte"
      "Uber Eats"       :expense "alimentacao"
      "PÃO DE AÇÚCAR-0021" :expense "mercado"
      "MERCADO LIVRE"   :expense "outro"
      "Salário"         :income  "salario"
      "Salário"         :expense "outro"
      "Estorno farmácia" :income "outro"
      "Metropolitana"   :expense "outro"
      "12345"           :expense "outro"
      ""                :expense "outro"
      "aluguel"         :expense "moradia"
      "internet"        :expense "contas"
      "supermercado"    :expense "mercado"
      "restaurante"     :expense "alimentacao"
      "escola"          :expense "educacao"
      "creche"          :expense "filhos"
      "petz"            :expense "pets"
      "roupas"          :expense "vestuario"
      "barbearia"       :expense "beleza"
      "cinema"          :expense "lazer"
      "netflix"         :expense "assinatura"
      "hotel"           :expense "viagem"
      "iptu"            :expense "impostos"
      "seguradora"      :expense "seguros"
      "financiamento"   :expense "dividas"
      "cdb"             :expense "investimentos"
      "dividendos"      :income  "renda-extra"
      "COMPRA CARTAO 1234 FARMÁCIA SÃO JOÃO" :expense "saude")))

(defn- used
  "Returns how often a person gave a category to a description."
  [description
   category
   times
   day]
  {:description description
   :direction   :expense
   :category    category
   :count       times
   :last-use    (sample/date day)})

(deftest what-the-person-did-wins
  (let [hobby       (sample/owned-category 1 "Violão")
        gone        (assoc (sample/owned-category 2 "Antiga") :removed? true)
        pets        (sample/owned-category 3 "pets")
        suggestions (suggestion/learn
                     [(used "Loja 1" "transporte" 2 "2026-04-30")
                      (used "Loja 2" (:id hobby) 3 "2026-01-01")
                      (used "Posto" (:id hobby) 1 "2026-01-01")
                      (used "Posto!" "transporte" 1 "2026-01-02")
                      (used "Feira" (:id gone) 9 "2026-01-02")
                      (used "123" (:id hobby) 9 "2026-01-02")]
                     (category/all [hobby gone pets]))]
    (are [reason direction description code]
         (= code (suggestion/suggest suggestions direction description))
      "the most frequent one"         :expense "LOJA 77" (:id hobby)
      "learned from what goes out"    :income  "LOJA 77" builtin/other
      "the latest one of a draw"      :expense "posto"   "transporte"
      "never a removed category"      :expense "feira"   builtin/other
      "a number is not a name"        :expense "456"     builtin/other
      "it replaced the built-in one"  :expense "petz"    (:id pets))))

(deftest uses-of-the-same-store-count-together
  (is (= "transporte"
         (suggestion/suggest
          (suggestion/learn [(used "Loja Zeta" "lazer" 2 "2026-04-30")
                             (used "LOJA ZETA 11" "transporte" 1 "2026-04-01")
                             (used "LOJA ZETA 12" "transporte" 1 "2026-04-02")
                             (used "LOJA *ZETA 13" "transporte" 1 "2026-04-03")]
                            (category/all []))
          :expense
          "Loja Zeta 99"))))

;; Categories

(deftest a-new-category
  (is (= {:label "Violão" :icon "🏷️"}
         (category/check-new {:label "  Violão " :icon ""})))
  (is (= :duplicate
         (sample/error-of (category/check-new {:label "moradia" :icon ""}))))
  (is (= ["label" "icon"]
         (sample/fields-of
          (category/check-new {:label "" :icon "xxxxxxxxxxxxxxxxx"})))))

(deftest one-that-is-older-than-the-built-in-replaces-it
  (let [pets   (sample/owned-category 1 "pets")
        in-use (fn [own]
                 (->> (category/all [own])
                      (filter #(#{"pets" "Pets"} (:label %)))
                      (remove :removed?)
                      (map :id)))]
    (is (= [(:id pets)] (in-use pets)))
    (is (= ["pets"] (in-use (assoc pets :removed? true))))))
