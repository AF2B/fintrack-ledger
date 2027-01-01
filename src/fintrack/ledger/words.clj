(ns fintrack.ledger.words
  "Compares what people and banks write in a hurry."
  (:require
   [clojure.string :as str]
   [fintrack.text :as text])
  (:import
   (java.text Normalizer Normalizer$Form)))

(set! *warn-on-reflection* true)

(defn plain
  "Returns a text in lower case and without accents, so that farmacia finds
   Farmácia.
   - written: any text"
  ^String [written]
  (-> (text/lower written)
      (Normalizer/normalize Normalizer$Form/NFD)
      (str/replace #"\p{Mn}" "")))

(defn name-key
  "Returns a name without case, accents and repeated spaces.
   - written: any text"
  [written]
  (plain (text/squeeze written)))

(defn merchant
  "Reduces a description to its words. Banks add numbers to the name of a store,
   and they change every time: UBER *TRIP 8842 is uber trip.
   - description: the description of an entry"
  [description]
  (str/join " " (re-seq #"\p{L}+" (plain description))))
