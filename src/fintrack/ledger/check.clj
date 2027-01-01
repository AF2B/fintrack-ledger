(ns fintrack.ledger.check
  "What the rules of every input have in common. A failure has the names of the
   fields, never their values: they may be personal."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.identifier :as identifier]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]))

(set! *warn-on-reflection* true)

(def max-description
  "The longest description of an entry, in letters."
  200)

(def max-note
  "The longest note of an entry, in letters."
  1000)

(defn failures
  "Returns the names of the fields that are not valid.
   - rules: pairs of the name of a field and whether it is valid"
  [rules]
  (into [] (comp (remove second) (map first)) rules))

(defn invalid
  "Returns the failure that names fields.
   - names: the names of the fields that are not valid"
  [names]
  (railway/failure :invalid {:fields (vec names)}))

(defn accept
  "Returns a value whose every field is valid, or the failure.
   - rules: pairs of the name of a field and whether it is valid
   - value: the value"
  [rules value]
  (let [names (failures rules)]
    (if (empty? names)
      value
      (invalid names))))

(defn places
  "Returns the name of each place of a list, such as goals[3], without end.
   - list-name: the name of the list"
  [list-name]
  (map #(str list-name "[" % "]") (range)))

(defn place-rules
  "Returns the rules of a list: each place, and whether its item is valid.
   - list-name: the name of the list
   - valid?: tells whether an item is valid
   - items: the items"
  [list-name
   valid?
   items]
  (map vector (places list-name) (map (comp boolean valid?) items)))

(defn optional-text?
  "Tells whether a text fits. The database keeps every letter but one, which no
   keyboard writes.
   - limit: the most letters
   - text: the text"
  [limit ^String text]
  (and (neg? (.indexOf text (int 0)))
       (<= (.codePointCount text 0 (.length text)) limit)))

(defn text?
  "Tells whether a text has something, and no more than a number of letters.
   - limit: the most letters
   - text: the text"
  [limit text]
  (and (not (str/blank? text))
       (optional-text? limit text)))

(defn amount?
  "Tells whether an entry can have an amount.
   - amount: an amount in cents"
  [amount]
  (and (pos? amount)
       (<= amount money/max-amount)))

(defn link
  "Reads the identifier of something that an item refers to. The one made of
   zeros refers to nothing.
   - value: what the JSON has"
  [value]
  (let [found (fields/identifier value)]
    (when (not= identifier/nobody found)
      found)))
