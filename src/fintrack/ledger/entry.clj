(ns fintrack.ledger.entry
  "Entries: income and expenses, as a person records them.

   An entry is a map of :description, :category, :direction, :amount-cents,
   :date, :note and, when it is in one, the :account where the money came from
   or went to. A recorded one also has :id and :archived?, which tells that it
   belongs to a closed month or to an imported file, and no longer changes. It
   may have an :installment, which is its place in a plan, :has-receipt? when a
   file proves it, and :has-coupon? when the items of the purchase are known."
  (:require
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.service.fields :as fields]
   [fintrack.text :as text]))

(def fields
  "The fields of an entry. What is absent stays empty, and `check` reports it."
  {:description  (fields/default fields/text "")
   :category     (fields/optional fields/category)
   :direction    (fields/optional fields/direction)
   :amount-cents (fields/default fields/integer 0)
   :date         (fields/optional fields/date)
   :note         (fields/default fields/text "")
   :account      (fields/optional check/link)})

(def ^:private names
  "What an entry has, recorded or not."
  (keys fields))

(defn present
  "Returns a map without the keys that have nothing.
   - item: a map"
  [item]
  (reduce-kv (fn [found field value]
               (if (nil? value) (dissoc found field) found))
             item
             item))

(defn check
  "Returns an entry, without the spaces around its texts, or the failure with
   the names of the invalid fields.
   - draft: what a person wrote, as `fields` reads it"
  [draft]
  (let [{:keys [category direction amount-cents date]} draft

        description (text/strip (:description draft))
        note        (text/strip (:note draft))]
    (check/accept
     [["description" (check/text? check/max-description description)]
      ["note" (check/optional-text? check/max-note note)]
      ["category" (some? category)]
      ["direction" (some? direction)]
      ["amount_cents" (check/amount? amount-cents)]
      ["date" (some? date)]]
     (present (assoc (select-keys draft names)
                     :description description
                     :note note)))))

(defn signed-amount
  "Returns the amount of an entry, negative for an expense.
   - entry: the entry"
  [entry]
  (let [{:keys [direction amount-cents]} entry]
    (case direction
      :income  amount-cents
      :expense (- amount-cents))))

(defn maybe-same-account?
  "Tells whether two entries that are otherwise equal can be the same one.
   Without an account on one of the sides, nothing tells them apart.
   - one: an account, or nil
   - other: another one, or nil"
  [one other]
  (or (nil? one) (nil? other) (= one other)))

(defn in-account
  "Returns the same entry in another account.
   - entry: the entry
   - account: the identifier of the account, or nil"
  [entry account]
  (if account
    (assoc entry :account account)
    (dissoc entry :account)))

(defn month-of
  "Returns the month of an entry.
   - entry: the entry"
  [entry]
  (calendar/month-of (:date entry)))

(defn unrecorded
  "Returns only what a person wrote of an entry that may be recorded.
   - entry: the entry"
  [entry]
  (select-keys entry names))

(defn shown
  "Returns an entry as the service tells it. That it is archived is told about
   its month.
   - entry: the entry"
  [entry]
  (dissoc entry :archived?))

(defn by-month
  "Returns the entries of each month.
   - entries: the entries"
  [entries]
  (group-by month-of entries))

(defn marked
  "Adds a mark to a description, such as \" [QUITADO]\", that still fits in it.
   - description: the description
   - mark: the mark"
  [description mark]
  (if (str/ends-with? description mark)
    description
    (str (text/at-most description (- check/max-description (count mark)))
         mark)))
