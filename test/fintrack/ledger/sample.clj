(ns fintrack.ledger.sample
  "Synthetic values that many tests use."
  (:require
   [borba.railway :as railway]
   [clojure.test.check.generators :as gen]
   [fintrack.calendar :as calendar]
   [fintrack.category :as category]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.service.fields :as fields]
   [fintrack.service.json :as json])
  (:import
   (java.util UUID)))

(set! *warn-on-reflection* true)

(def tries
  "How many times a property is tried."
  100)

(defn date
  "Returns a day.
   - written: the day, as 2026-04-15"
  [written]
  (or (calendar/parse-date written)
      (throw (ex-info "the test has an invalid day" {:day written}))))

(defn month
  "Returns a month.
   - written: the month, as 2026-04"
  [written]
  (or (calendar/parse-month written)
      (throw (ex-info "the test has an invalid month" {:month written}))))

(defn id
  "Returns an identifier that a test can write.
   - number: a number of its own"
  [number]
  (UUID. 1 number))

(defn fields-of
  "Returns the fields that a failure names, or nil when there is none.
   - result: a value or a failure"
  [result]
  (when (railway/left? result)
    (:fields (railway/unwrap result))))

(defn error-of
  "Returns the code of a failure, or nil when there is none.
   - result: a value or a failure"
  [result]
  (when (railway/left? result)
    (:error (railway/unwrap result))))

(defn- entry
  [direction description category amount day]
  {:description  description
   :category     category
   :direction    direction
   :amount-cents amount
   :date         (date day)
   :note         ""})

(defn spent
  "Returns an expense.
   - description: what it is
   - category: the code of its category
   - amount: how much, in cents
   - day: when"
  [description category amount day]
  (entry :expense description category amount day))

(defn earned
  "Returns an income.
   - description: what it is
   - category: the code of its category
   - amount: how much, in cents
   - day: when"
  [description category amount day]
  (entry :income description category amount day))

(defn recorded
  "Returns an entry as the ledger keeps it.
   - one: the entry
   - number: the number of its identifier (default: 0)"
  ([one]
   (recorded one 0))
  ([one number]
   (assoc one :id (id number))))

(defn repeating
  "Returns an entry that repeats every month.
   - number: the number of its identifier
   - description: what it is
   - direction: :income or :expense
   - amount: how much, in cents
   - day: the day of the month"
  [number description direction amount day]
  {:id             (id number)
   :description    description
   :category       category/other
   :direction      direction
   :amount-cents   amount
   :note           ""
   :day            day
   :applied-months []
   :last-month     nil})

(defn days-from
  "Returns the days from one on.
   - size: how many
   - start: the first one"
  [size start]
  (mapv #(calendar/add-days start %) (range size)))

(defn owned-category
  "Returns a category that a person created.
   - number: the number of its identifier
   - label: its name"
  [number label]
  {:id       (category/custom (id number))
   :label    label
   :icon     "x"
   :income   false
   :removed? false})

(defn account
  "Returns an account that starts with nothing.
   - number: the number of its identifier
   - account-name: its name
   - removed?: whether the person removed it"
  [number account-name removed?]
  {:id            (id number)
   :name          account-name
   :initial-cents 0
   :removed?      removed?})

;; Purchases

(def market
  "A store."
  "Mercado Azul")

(def corner
  "Another store."
  "Mercado Verde")

(defn purchase
  "Returns a coupon.
   - number: a number of its own
   - store: where it was bought
   - day: when
   - items: what was bought"
  [number store day items]
  {:access-key  (format "%044d" number)
   :store       store
   :date        (date day)
   :total-cents 1
   :items       items})

(defn item
  "Returns some units of a product.
   - description: the product
   - units: how many
   - price: what each one costs, in cents"
  [description units price]
  {:description      description
   :code             ""
   :quantity-e4      (* units coupon/quantity-scale)
   :unit             "UN"
   :unit-price-cents price
   :total-cents      price})

;; Generating

(def amounts
  "Generates an amount that an entry may have, in cents."
  (gen/one-of [(gen/choose 1 1000) (gen/choose 1 100000000000)]))

(defn texts
  "Returns a generator of what a person can type. It has no control character: a
   cell of a spreadsheet does not hold one.
   - longest: the most characters"
  [longest]
  (gen/fmap #(apply str %)
            (gen/vector (gen/elements
                         "aeiouAEIOU áéíãç#-_.,;=0123456789&<\"漢ñ")
                        0
                        longest)))

(defn sent
  "Returns what a draft reads from JSON.
   - draft: the reader
   - value: what a client sends, as data"
  [draft value]
  (let [found (draft (json/parse (json/write value)))]
    (if (fields/wrong? found)
      (throw (ex-info "the test sends what nobody reads" {}))
      found)))
