(ns fintrack.ledger.spreadsheet.reading
  "Reads the entries of any spreadsheet, whoever made it: the columns are found
   by their names."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.category :as category]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.spreadsheet.layout :as layout]
   [fintrack.ledger.spreadsheet.words :as words]
   [fintrack.ledger.suggestion :as suggestion]
   [fintrack.table :as table]
   [fintrack.table.name :as table-name]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def ^:private usual-description "Lançamento")
(def ^:private note-separator " · ")
(def ^:private unknown-category-note "Categoria no arquivo: ")
(def ^:private unknown-account-note "Conta no arquivo: ")

;; Names

(defn- name-key
  "Keeps a name that has only symbols, such as an emoji."
  [written]
  (let [folded (table-name/fold written)]
    (if (= "" folded) (text/strip written) folded)))

(defn- search-by
  "Returns a search by the key of each item. The first one of each key wins, and
   a removed one gives way to a current one."
  [key-of items]
  (reduce (fn [found item]
            (update found (key-of item) #(or % item)))
          {}
          (sort-by (comp boolean :removed?) items)))

(defn finder-of
  "Returns what finds the categories and the accounts that the cells of a file
   name.
   - known: what the ledger knows about the owner of the file: every one of the
     :categories and of the :accounts, the removed ones included, and the
     :suggestions, which find the category of a line that names none"
  [known]
  (let [{:keys [categories accounts suggestions]} known]
    {:category-names  (search-by (comp name-key :label) categories)
     :category-codes  (search-by :id categories)
     ;; Two accounts may only differ in an accent.
     :account-names   (account/by-name accounts)
     :account-keys    (search-by (comp name-key :name) accounts)
     :suggestions     suggestions}))

(defn- find-category
  "Looks for the exact name first: what the person created wins over what a word
   usually means."
  [{:keys [category-names category-codes]} written]
  (or (category-names (name-key written))
      (category-codes (text/lower written))
      (words/category-named written)))

(defn- find-account
  [{:keys [account-names account-keys]} written]
  (or (account-names (text/lower (text/strip written)))
      (:id (account-keys (name-key written)))))

;; Notes

(defn- letters
  "Counts the letters of a text, where an emoji is one."
  [^String written]
  (.codePointCount written 0 (.length written)))

(defn- with-note
  "Adds a text to the note of a line, unless both do not fit."
  [note added]
  (let [kept (if (= "" note) added (str note note-separator added))]
    (if (> (letters kept) check/max-note) note kept)))

(defn- fitted
  "Shortens a description that is too long. The note then keeps the whole one."
  [description note]
  (if (<= (letters description) check/max-description)
    [description note]
    [(text/at-most description check/max-description)
     (with-note note description)]))

(defn- category-of
  "Returns the category that a line names, and its note."
  [finder
   written
   note]
  (if (= "" written)
    [(category/builtin category/other) note]
    (if-let [found (find-category finder written)]
      [found note]
      [(category/builtin category/other)
       (with-note note (str unknown-category-note written))])))

(defn- account-of
  "Returns the account of a line, and its note. A bank writes the number of the
   account in every line: that is not a name to keep."
  [finder
   written
   note]
  (let [found (when-not (= "" written) (find-account finder written))]
    (if (or (= "" written) found (Character/isDigit (int (first written))))
      [found note]
      [nil (with-note note (str unknown-account-note written))])))

(defn unknown-account
  "Reads back the account that a note keeps because the owner does not have it,
   as its :name and the rest of the :note. Returns nil when there is none, or
   when it could not be created.
   - note: the note of an entry that was read from a file"
  [note]
  (let [mark  unknown-account-note
        start (str/last-index-of note mark)]
    (when start
      (let [before (subs note 0 start)
            ;; A person may have written it in the middle of a sentence.
            kept   (if (= "" before)
                     ""
                     (text/without-suffix before note-separator))
            named  (account/check
                    {:name          (subs note (+ start (count mark)))
                     :initial-cents 0})]
        (when (and kept (not (railway/left? named)))
          {:name (:name named) :note kept})))))

;; Amounts

(defn- worded
  "Accepts the minus of an expense, which the word already tells. In what comes
   in, it contradicts the word."
  [direction amount]
  [direction (if (= :expense direction) (abs amount) amount)])

(defn- signed
  [amount]
  (if (neg? amount)
    [:expense (- amount)]
    [:income amount]))

(defn- divided
  "Reads the amount from the column that has one. The other may be empty or
   zero, but a line with both is not one entry."
  [credit debit]
  (cond
    (zero? credit) (worded :expense debit)
    (zero? debit)  [:income credit]
    :else          [:expense 0]))

(defn- money-of
  "Returns the direction and the amount of a line. What is not clear is nil, or
   zero.
   - layout: the layout of the sheet
   - income?: whether the category is only for money that comes in
   - row: the line"
  [layout
   income?
   row]
  (let [amount-of #(or (layout/amount-in layout % row) 0)
        amount    (amount-of :amount)]
    (case (:signs layout)
      :by-word     (worded (words/direction-named
                            (:text (layout/cell-in layout :direction row)))
                           amount)
      :by-column   (divided (amount-of :credit) (amount-of :debit))
      :by-minus    (signed amount)
      :by-card     (signed (- amount))
      :by-spending [(if income? :income :expense) amount])))

;; Lines

(defn- moves-money?
  "Tells whether a line has an amount. The person must know about one that
   nobody can read."
  [layout row]
  (boolean (some (fn [column]
                   (and (not= "" (:text (layout/cell-in layout column row)))
                        (not= 0 (layout/amount-in layout column row))))
                 layout/money-columns)))

(defn- entry?
  "Leaves out the lines that nobody would call an entry: sums, balances, a
   header that repeats on each page and the notes of the bank at the end. Banks
   also list what moved no money, such as a waived fee."
  [layout row]
  (let [date        (:text (layout/cell-in layout :date row))
        description (:text (layout/cell-in layout :description row))]
    (cond
      ;; A sum, or the number of a line that was left blank.
      (= "" date description)
      false

      (= (:cells row) (get-in layout [:header :titles :cells]))
      false

      (and (nil? (layout/date-in layout row))
           (or (words/total? date) (words/total? description)))
      false

      ;; Typed by a person: anything that is missing is a mistake.
      (and (layout/column? layout :category) (not= :by-card (:signs layout)))
      true

      :else
      (and (moves-money? layout row) (not (words/balance? description))))))

(defn- description-of
  "The category names the entry when nothing else does. The line only has a
   problem when the file has descriptions and this one is missing."
  [layout row]
  (let [description (:text (layout/cell-in layout :description row))
        category    (:text (layout/cell-in layout :category row))]
    (cond
      (not= "" description)                 description
      (not= "" category)                    category
      (layout/column? layout :description) ""
      :else                                 usual-description)))

(defn- column-of
  "Names the column of a field as the file does, or by its usual name."
  [layout field]
  (let [columns (if (= "amount_cents" field)
                  [:amount :debit :credit]
                  [(keyword field)])]
    (or (some #(layout/title-of layout %) columns)
        (words/usual-name (first columns)))))

(defn- read-line-of
  "Returns the entry of a line, or the failure. What cannot be read stays empty:
   the rules of the entry then report it together with everything else."
  [finder
   layout
   row]
  (let [text-in                 #(:text (layout/cell-in layout % row))
        [named note]            (category-of finder
                                             (text-in :category)
                                             (text-in :note))
        [description long-note] (fitted (description-of layout row) note)
        ;; The last part of the note: `unknown-account` reads it back.
        [account whole-note]    (account-of finder (text-in :account) long-note)
        [direction amount]      (money-of layout (:income named) row)]
    (entry/check
     {:description  description
      :category     (cond
                      (not= "" (text-in :category)) (:id named)
                      direction                     (suggestion/suggest
                                                     (:suggestions finder)
                                                     direction
                                                     description)
                      :else                         category/other)
      :direction    direction
      :amount-cents amount
      :date         (layout/date-in layout row)
      :note         whole-note
      :account      account})))

(defn- problem-lines
  "Returns the failure that tells where each problem is."
  [lines]
  (railway/failure :invalid-lines {:lines (vec lines)}))

(defn- read-lines
  "Returns the :entries of a sheet, and its :problems.
   - finder: what `finder-of` returned
   - source: how the person knows the sheet
   - layout: its layout"
  [finder
   source
   layout]
  (reduce (fn [found row]
            (let [one (read-line-of finder layout row)]
              (if (railway/left? one)
                (update found
                        :problems
                        into
                        (map (fn [field]
                               {:file   source
                                :line   (:number row)
                                :column (column-of layout field)}))
                        (:fields (railway/unwrap one)))
                (update found :entries conj one))))
          {:entries [] :problems []}
          (filter #(entry? layout %) (:rows-below (:header layout)))))

(defn- chosen
  "A file of FinTrack has the entries in one sheet, and the others only repeat
   them in another way."
  [layouts]
  (if-let [own (first (filter #(= words/entries-sheet (first %)) layouts))]
    [own]
    layouts))

(defn read-from
  "Reads a file, all of it or nothing. Returns the entries, or the failure
   :invalid-lines with every one of the :lines that has a problem.

   A category that the owner does not have is not a problem: the entry goes to
   `category/other`, and its note keeps the name. The note also keeps the name
   of an unknown account.
   - finder: what `finder-of` returned
   - file-name: the name of the file, to report its problems
   - content: the whole file, a byte array"
  [finder
   file-name
   content]
  (let [whole-file (fn [problem]
                     (problem-lines [{:file   file-name
                                      :line   0
                                      :column problem}]))
        sheets     (table/read-sheets content)]
    (if (railway/left? sheets)
      (whole-file (table/explain (:error (railway/unwrap sheets))))
      (let [layouts (chosen (for [sheet sheets
                                  :let  [found (layout/layout-of sheet)]
                                  :when found]
                              [(:name sheet) found]))
            source  (if (next layouts)
                      #(str file-name " (" % ")")
                      (constantly file-name))

            {:keys [entries problems]}
            (apply merge-with
                   into
                   (map (fn [[sheet-name layout]]
                          (read-lines finder (source sheet-name) layout))
                        layouts))]
        (cond
          (empty? layouts)
          (whole-file "nenhuma aba tem uma coluna de data e uma de valor")

          (seq problems)
          (problem-lines problems)

          (empty? entries)
          (whole-file "a planilha não tem lançamentos")

          :else
          entries)))))
