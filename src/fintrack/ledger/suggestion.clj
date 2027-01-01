(ns fintrack.ledger.suggestion
  "Finds the category of an entry by its description. What the person did before
   wins over what a word usually means."
  (:require
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.category :as category]
   [fintrack.ledger.keyword :as keyword]
   [fintrack.ledger.words :as words]
   [fintrack.text :as text]))

(defn- replacements
  "Returns the category that a new entry may have for each one that the person
   has. A built-in one that the person replaced leads to the one that took its
   place."
  [categories]
  (let [label-key (comp text/lower :label)
        current   (into {}
                        (comp (remove :removed?) (map (juxt label-key :id)))
                        categories)]
    (into {}
          (keep (fn [{:keys [id] :as known}]
                  (when-let [replacement (current (label-key known))]
                    [id replacement])))
          categories)))

(defn- latest
  [one other]
  (if (or (nil? one) (calendar/after? other one)) other one))

(defn- favorite
  "Returns the most common category, and the latest one when two are as common."
  [habits]
  (->> habits
       (sort (fn [[one-category one] [other-category other]]
               (compare [(:count other) (:last-use other) one-category]
                        [(:count one) (:last-use one) other-category])))
       ffirst))

(defn learn
  "Learns from the entries that a person already has. The many descriptions of a
   store count together.
   - uses: how often the person gave a category to a description, in any order:
     maps of :description, :direction, :category, :count and :last-use
   - categories: every category of the person, the removed ones included"
  [uses categories]
  (let [in-use (replacements categories)]
    {:in-use  in-use
     :learned (-> (reduce (fn [stores {:keys [description direction last-use]
                                       :as   observed}]
                            (let [merchant (words/merchant description)
                                  category (in-use (:category observed))]
                              (if (or (str/blank? merchant) (nil? category))
                                stores
                                (update-in stores
                                           [[merchant direction] category]
                                           (fn [habit]
                                             {:count    (+ (:count habit 0)
                                                           (:count observed))
                                              :last-use (latest
                                                         (:last-use habit)
                                                         last-use)})))))
                          {}
                          uses)
                  (update-vals favorite))}))

(defn suggest
  "Returns the category that an entry probably has, or the one of what has no
   better one.
   - suggestions: what `learn` returned
   - direction: :income or :expense
   - description: the description of the entry"
  [suggestions
   direction
   description]
  (let [{:keys [learned in-use]} suggestions

        merchant (words/merchant description)]
    (or (learned [merchant direction])
        (some-> (keyword/usual-category direction merchant) in-use)
        category/other)))
