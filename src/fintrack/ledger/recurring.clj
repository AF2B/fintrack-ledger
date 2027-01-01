(ns fintrack.ledger.recurring
  "Entries that repeat every month.

   One is a map with what its entries have, without a date, and the :day, which
   becomes the last one in a shorter month. A recorded one has :id,
   :applied-months, which are the ones that received the entry, :last-month, the
   last of them or nil, and :first-month when the person decided to repeat from
   it."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.summary :as summary]
   [fintrack.service.fields :as fields]))

(def fields
  "The fields of a recurring entry. What is absent stays empty, and `check`
   reports it."
  (-> entry/fields
      (dissoc :date)
      (assoc :day (fields/default fields/integer 0))))

(def draft
  "Reads what a person writes about a recurring entry."
  (fields/object fields))

(defn check
  "Returns a recurring entry, without the spaces around its texts, or the
   failure with the names of the invalid fields.
   - any-day: any day: the rules of an entry ask for one
   - written: what a person wrote, as `fields` reads it"
  [any-day written]
  (let [day     (:day written)
        checked (entry/check (assoc written :date any-day))
        names   (concat (when (railway/left? checked)
                          (:fields (railway/unwrap checked)))
                        (check/failures [["day" (<= 1 day 31)]]))]
    (if (seq names)
      (check/invalid names)
      (-> checked
          (dissoc :date)
          (assoc :day day)))))

(defn entry-in
  "Returns the entry that a recurring one creates in a month.
   - month: the month
   - one: the recurring entry"
  [month one]
  (entry/unrecorded (assoc one :date (calendar/day-in month (:day one)))))

(defn started?
  "Tells whether a month is not before the one that the entry repeats from.
   - month: the month
   - one: the recurring entry"
  [month one]
  (let [{:keys [first-month]} one]
    (or (nil? first-month)
        (not (calendar/before? month first-month)))))

(defn expected-in?
  "Tells whether a month is still to receive the entry. Once applied, what a
   person changed or deleted there stays that way.
   - month: the month
   - one: the recurring entry"
  [month one]
  (let [{:keys [applied-months]} one]
    (and (started? month one)
         (not-any? #(= month %) applied-months))))

(defn summarize
  "Returns the summary of what every month has at least: each recurring entry
   comes once in it.
   - recurring: the recurring entries"
  [recurring]
  (summary/summarize recurring))
