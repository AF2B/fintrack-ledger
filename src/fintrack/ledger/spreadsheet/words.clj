(ns fintrack.ledger.spreadsheet.words
  "The words that people and banks use in their spreadsheets, which are in
   spreadsheet.edn."
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [fintrack.category :as category]
   [fintrack.table.name :as table-name]))

(def entries-sheet
  "The sheet that has the entries in the files of FinTrack."
  "Lançamentos")

(def ^:private known
  (-> "fintrack/ledger/spreadsheet.edn" io/resource slurp edn/read-string))

(defn- meanings
  "Turns lists, which are easy to read, into a search by word."
  [lists]
  (into {}
        (for [[meaning names] lists
              one-name        names]
          [one-name meaning])))

(def ^:private directions (meanings (:directions known)))
(def ^:private categories (meanings (:categories known)))
(def ^:private balances (set (:balances known)))

(defn names
  "Returns every name that a column may have.
   - column: what the column is for, such as :date"
  [column]
  (get-in known [:columns column :names]))

(defn usual-name
  "Returns how the files of FinTrack name a column.
   - column: what the column is for, such as :date"
  [column]
  (get-in known [:columns column :usual]))

(defn direction-named
  "Returns the direction that a cell names, or nil.
   - written: the text of the cell"
  [written]
  (directions (table-name/fold written)))

(defn category-named
  "Returns the built-in category that other programs and people call by a name,
   or nil.
   - written: the name"
  [written]
  (some-> (table-name/fold written) categories category/builtin))

(defn balance?
  "Tells whether a line of a statement tells the balance: it is not an entry.
   - written: what the line is"
  [written]
  (contains? balances (table-name/fold written)))

(defn total?
  "Tells whether a text begins the line that sums the others. A whole word
   counts: totalpass is not a total.
   - written: the text"
  [written]
  (let [folded (table-name/fold written)]
    (boolean (some #(or (= folded %) (str/starts-with? folded (str % " ")))
                   (:totals known)))))
