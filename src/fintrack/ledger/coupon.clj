(ns fintrack.ledger.coupon
  "Fiscal coupons: what was bought with an entry, as the store declared it.

   A coupon is a map of :access-key, which identifies a purchase in the whole
   country, :store, :date, :total-cents and :items. An item has :description,
   :code, :quantity-e4, in ten-thousandths of the :unit, :unit-price-cents, zero
   for what came for free, and :total-cents."
  (:require
   [fintrack.ledger.check :as check]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]
   [fintrack.text :as text]))

(def quantity-scale
  "How many ten-thousandths a unit has."
  10000)

(def max-quantity
  "The largest quantity: a hundred thousand units."
  (* 100000 quantity-scale))

(def match-days
  "How many days away from the purchase a bank may record it."
  3)

(def ^:private max-items
  "It is more than any purchase has."
  1000)

(def ^:private max-unit-price
  "It is a million reais."
  100000000)

(defn access-key?
  "Tells whether a text is an access key: 44 letters and digits.
   - written: the text"
  [written]
  (boolean (re-matches #"[0-9A-Z]{44}" written)))

(def access-key
  "Reads an access key from an address."
  (fields/reading #(when (and (string? %) (access-key? %)) %)))

(def ^:private item
  (fields/object {:description      (fields/default fields/text "")
                  :code             (fields/default fields/text "")
                  :quantity-e4      (fields/default fields/integer 0)
                  :unit             (fields/default fields/text "")
                  :unit-price-cents (fields/default fields/integer 0)
                  :total-cents      (fields/default fields/integer 0)}))

(def fields
  "The fields of a coupon. What is absent stays empty, and `check` reports it."
  {:access-key  (fields/default fields/text "")
   :store       (fields/default fields/text "")
   :date        (fields/optional fields/date)
   :total-cents (fields/default fields/integer 0)
   :items       (fields/default (fields/many item) [])})

(def draft
  "Reads a coupon."
  (fields/object fields))

(defn- item?
  [{:keys [description code quantity-e4 unit unit-price-cents total-cents]}]
  (and (check/text? check/max-description (text/strip description))
       (check/optional-text? check/max-description code)
       (check/optional-text? check/max-description unit)
       (< 0 quantity-e4 (inc max-quantity))
       (<= 0 unit-price-cents max-unit-price)
       (<= 0 total-cents money/max-amount)))

(defn check
  "Returns a coupon, or the failure with the names of the invalid fields and
   items, such as items[2].
   - written: what `fields` reads"
  [written]
  (let [{:keys [store date total-cents items]} written]
    (check/accept
     (concat [["access_key" (access-key? (:access-key written))]
              ["store" (check/text? check/max-description (text/strip store))]
              ["date" (some? date)]
              ["total_cents" (check/amount? total-cents)]
              ["items" (<= 1 (count items) max-items)]]
             (check/place-rules "items" item? items))
     written)))
