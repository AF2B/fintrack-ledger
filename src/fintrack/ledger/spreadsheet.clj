(ns fintrack.ledger.spreadsheet
  "Writes the entries in a file of Excel, which the reader accepts back."
  (:require
   [fintrack.direction :as direction]
   [fintrack.ledger.spreadsheet.words :as words]
   [fintrack.ledger.summary :as summary]
   [fintrack.table.writing :as writing]))

(def ^:private number-width "In letters." 9)
(def ^:private text-width "In letters." 28)

(def ^:private columns
  [:date :description :category :direction :amount :note :account])

(defn- headings
  [titles]
  (mapv #(vector :heading %) titles))

(defn- entries-sheet
  [entries
   categories
   accounts]
  (let [labels (into {} (map (juxt :id :label)) categories)
        names  (into {} (map (juxt :id :name)) accounts)]
    {:name   words/entries-sheet
     :widths (into [number-width] (map (constantly text-width)) columns)
     :rows   (into [(headings (cons "#" (map words/usual-name columns)))]
                   (map-indexed
                    (fn [place {:keys [account] :as entry}]
                      [[:count (inc place)]
                       [:day (:date entry)]
                       [:label (:description entry)]
                       [:label (labels (:category entry) "")]
                       [:label (direction/label (:direction entry))]
                       [:amount (:amount-cents entry)]
                       [:label (:note entry)]
                       [:label (names account "")]]))
                   entries)}))

(defn- totals-sheet
  [{:keys [income-cents expense-cents balance-cents]}]
  (let [total-of #(vector :label (str "Total " (direction/label %) "s"))]
    {:name   "Resumo"
     :widths [text-width text-width]
     :rows   [(headings ["Métrica" "Valor (R$)"])
              [(total-of :income) [:amount income-cents]]
              [(total-of :expense) [:amount expense-cents]]
              [[:label "Saldo Final"] [:amount balance-cents]]]}))

(defn write
  "Returns a file, a byte array, with a sheet of entries and a sheet of totals.
   - entries: the entries, in the order to write
   - categories: every category that the entries may have
   - accounts: every account that the entries may have"
  [entries
   categories
   accounts]
  (writing/workbook [(entries-sheet entries categories accounts)
                     (totals-sheet (summary/summarize entries))]))
