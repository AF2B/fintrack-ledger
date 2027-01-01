(ns fintrack.ledger.category
  "The categories that a person has: the built-in ones and their own. An own one
   is a map of :id, :label, :icon and :removed?. A removed one still names old
   entries, and no new entry may use it."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.category :as category]
   [fintrack.ledger.check :as check]
   [fintrack.service.fields :as fields]
   [fintrack.text :as text]))

(set! *warn-on-reflection* true)

(def ^:private max-name 40)

(def ^:private max-icon
  "An emoji may take several letters."
  16)

(def ^:private usual-icon "🏷️")

(def draft
  "Reads what a person chooses for a category of their own."
  (fields/object {:label (fields/default fields/text "")
                  :icon  (fields/default fields/text "")}))

(defn- same-name?
  [one other]
  (.equalsIgnoreCase ^String one other))

(defn check
  "Returns a label, without the spaces around it and with an icon, or the
   failure with the names of the invalid fields. A person may have a category
   older than the built-in one of the same name.
   - written: a map of :label and :icon"
  [written]
  (let [chosen (text/strip (:label written))
        icon   (text/strip (:icon written))
        icon   (if (str/blank? icon) usual-icon icon)]
    (check/accept [["label" (check/text? max-name chosen)]
                   ["icon" (check/text? max-icon icon)]]
                  {:label chosen :icon icon})))

(defn check-new
  "Returns a label that no built-in category has, or the failure.
   - written: a map of :label and :icon"
  [written]
  (let [checked (check written)]
    (cond
      (railway/left? checked)
      checked

      (some #(same-name? (:label checked) (:label %)) category/builtins)
      (railway/failure :duplicate)

      :else
      checked)))

(defn all
  "Returns the built-in categories and then the ones of a person. A built-in one
   is out of use while the person has one with its name, created before it
   existed: nobody sees the same name twice in a list.
   - own: the categories of the person"
  [own]
  (let [current   (into [] (comp (remove :removed?) (map :label)) own)
        replaced? (fn [builtin]
                    (boolean (some #(same-name? (:label builtin) %) current)))]
    (into (mapv #(assoc % :removed? (replaced? %)) category/builtins)
          own)))
