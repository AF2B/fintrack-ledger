(ns fintrack.ledger.keyword
  "What a description is usually about. The words are in
   resources/fintrack/ledger/keywords.edn."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]))

(def ^:private longest-keyword
  "How many words the longest keyword has."
  3)

(defn- by-keyword
  [lists]
  (into {}
        (for [[category words] lists
              word             words]
          [word category])))

(def ^:private keywords
  (-> (io/resource "fintrack/ledger/keywords.edn")
      slurp
      edn/read-string
      (update-vals by-keyword)))

(defn usual-category
  "Returns the category that the words of a store suggest, or nil. The longest
   keyword wins: uber eats is food, though uber alone is transport.
   - direction: :income or :expense
   - merchant: the words of the store"
  [direction merchant]
  (let [known (keywords direction)
        words (str/split merchant #" ")]
    (first (for [size  (range longest-keyword 0 -1)
                 run   (partition size 1 words)
                 :let  [category (known (str/join " " run))]
                 :when category]
             category))))
