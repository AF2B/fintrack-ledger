(ns fintrack.ledger.spreadsheet.layout
  "Finds out where a sheet keeps each thing, and how it writes it.

   A layout is what the lines of a sheet share: its :header, how it writes the
   :dates and the :amounts, and its :signs, which tell the direction of an
   entry:
   - :by-word: a column says it
   - :by-column: one column has what comes in, and another has what goes out
   - :by-minus: what goes out is negative
   - :by-card: the statement of a credit card, where what was spent is positive
   - :by-spending: every amount is positive, and nothing tells the direction"
  (:require
   [fintrack.ledger.spreadsheet.words :as words]
   [fintrack.table.amount :as amount]
   [fintrack.table.date :as date]
   [fintrack.table.header :as header]))

(def money-columns
  "The columns that may have the amount of an entry."
  [:amount :credit :debit])

(defn column?
  "Tells whether the sheet has a column.
   - layout: the layout of the sheet
   - column: what the column is for, such as :date"
  [layout column]
  (header/column? (:header layout) (words/names column)))

(defn cell-in
  "Returns the cell of a line in a column.
   - layout: the layout of the sheet
   - column: what the column is for
   - row: the line"
  [layout
   column
   row]
  (header/cell-of (:header layout) (words/names column) row))

(defn title-of
  "Returns the name of a column as the file writes it, or nil.
   - layout: the layout of the sheet
   - column: what the column is for"
  [layout column]
  (header/title-of (:header layout) (words/names column)))

(defn amount-in
  "Returns the amount of a line in a column, or nil when the cell has none.
   - layout: the layout of the sheet
   - column: what the column is for
   - row: the line"
  [layout
   column
   row]
  (amount/parse (:amounts layout) (cell-in layout column row)))

(defn date-in
  "Returns the day of a line, or nil when the cell has none.
   - layout: the layout of the sheet
   - row: the line"
  [layout row]
  (date/parse (:dates layout) (cell-in layout :date row)))

(defn- amounts-of
  "Learns how some columns write their amounts."
  [found
   table
   columns]
  (amount/convention-of table
                        (keep #(header/position found (words/names %))
                              columns)))

;; Signs

(defn- moves?
  "Tells whether what each line did to the balance is its amount, or its amount
   with the other sign. Some line must have moved it."
  [sign balanced]
  (let [steps (map (fn [[_ before] [amount after]]
                     [(- after before) amount])
                   balanced
                   (rest balanced))]
    (and (some (comp not zero? second) steps)
         (every? (fn [[change amount]] (= change (* sign amount))) steps))))

(defn- balance-rises?
  "Tells whether each amount was added to the balance of the line before, or of
   the line after when the newest comes first. It is false when the sheet has no
   balance, or when the amounts could also have been taken away."
  [layout table]
  (let [balances     (amounts-of (:header layout) table [:balance])
        balanced     (into []
                           (keep (fn [row]
                                   (when-let [balance (amount/parse
                                                       balances
                                                       (cell-in layout
                                                                :balance
                                                                row))]
                                     ;; A line without an amount, such as the
                                     ;; balance of before, adds nothing.
                                     [(or (amount-in layout :amount row) 0)
                                      balance])))
                           (:rows-below (:header layout)))
        either-order [balanced (rseq balanced)]]
    (boolean (and (some #(moves? 1 %) either-order)
                  (not-any? #(moves? -1 %) either-order)))))

(defn- card?
  "No other statement uses these names together, nor tells the last digits of a
   card."
  [layout]
  (or (= ["date" "title" "amount"]
         (map #(title-of layout %) [:date :description :amount]))
      (header/column? (:header layout) ["final do cartao"])))

(defn- negative-entry?
  "Only an entry counts: a list of expenses may end with a negative sum."
  [layout row]
  (and (date-in layout row)
       (not (words/balance? (:text (cell-in layout :description row))))
       (some-> (amount-in layout :amount row) neg?)))

(defn- signs-of
  [layout table]
  (let [rows   (:rows-below (:header layout))
        words? #(words/direction-named (:text (cell-in layout :direction %)))]
    (cond
      (not (column? layout :amount))         :by-column
      (some words? rows)                     :by-word
      (card? layout)                         :by-card
      (some #(negative-entry? layout %) rows) :by-minus
      ;; It would have a minus, had anything gone out.
      (balance-rises? layout table)          :by-minus
      ;; No word is known, so every line reports it.
      (column? layout :direction)            :by-word
      :else                                  :by-spending)))

(defn- entries?
  "Tells whether a header names a date and an amount."
  [found]
  (let [has? #(header/column? found (words/names %))]
    (and (has? :date) (some has? money-columns))))

(defn layout-of
  "Returns the layout of a sheet, or nil when it has no entries. It looks for
   the first line that names a date and an amount, and learns from the whole
   sheet what one line does not tell.
   - table: a sheet"
  [table]
  (when-let [found (header/find-header entries? table)]
    (let [layout {:header  found
                  :dates   (date/convention-of
                            table
                            (header/position found (words/names :date)))
                  :amounts (amounts-of found table money-columns)}]
      (assoc layout :signs (signs-of layout table)))))
