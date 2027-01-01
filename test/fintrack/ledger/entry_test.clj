(ns fintrack.ledger.entry-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [are deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.tag :as tag]
   [fintrack.money :as money]))

(def ^:private market
  (sample/spent "Mercado" "alimentacao" 1 "2026-04-05"))

(defn- refused
  [change]
  (sample/fields-of (entry/check (merge market change))))

(deftest the-text-around-is-left-out
  (is (= (assoc market :note "x")
         (entry/check (assoc market :description "  Mercado " :note " x ")))))

(deftest every-invalid-field-is-told
  (is (= ["description" "note" "category" "direction" "amount_cents" "date"]
         (refused {:description  ""
                   :category     nil
                   :direction    nil
                   :amount-cents 0
                   :date         nil
                   :note         (str/join (repeat 1001 "x"))}))))

(deftest the-amount-has-a-limit
  (is (nil? (refused {:amount-cents money/max-amount})))
  (are [amount] (= ["amount_cents"] (refused {:amount-cents amount}))
    -1
    0
    (inc money/max-amount)))

(deftest a-character-that-the-database-refuses
  (is (= ["note"] (refused {:note "a\u0000b"}))))

(deftest the-tags-of-a-note
  (are [note tags] (= tags (tag/tags-of note))
    "dividido com a família"            []
    "hotel #férias"                     ["férias"]
    "#Praia e #casa-nova, #bebê_2027."  ["praia" "casa-nova" "bebê_2027"]
    "#férias #FERIAS"                   ["férias"]
    "#a#b"                              ["a"]
    "pedido #123"                       []
    "c#sharp"                           []
    "# #"                               []
    "##obra"                            ["obra"]))

(deftest a-tag-matches-whole-whatever-the-accents
  (is (tag/has-tag? "FERIAS" "hotel #férias"))
  (is (not (tag/has-tag? "fer" "hotel #férias"))))

(check/defspec tags-that-are-written-again-read-back sample/tries
  (prop/for-all [note (sample/texts 40)]
    (let [tags  (tag/tags-of note)
          again (str/join " " (map #(str "#" %) tags))]
      (and (= tags (tag/tags-of again))
           (every? #(tag/has-tag? % again) tags)))))
