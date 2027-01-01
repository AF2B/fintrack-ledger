(ns fintrack.ledger.tag
  "Tags that a person writes in a note, as in #férias."
  (:require
   [fintrack.ledger.summary :as summary]
   [fintrack.ledger.words :as words]
   [fintrack.text :as text]))

(def ^:private tag-form
  "A mark that does not come right after a word, and a word with a letter in it:
   \"pedido #123\" has no tag. Accents may come as a mark after the letter."
  (let [inside "[-_\\p{L}\\p{Nd}\\p{Mn}]"]
    (re-pattern (str "(?<!" inside ")#(" inside "*\\p{L}" inside "*)"))))

(defn tags-of
  "Returns the tags of a note, in lower case, without the mark and in the order
   they were written. One that repeats, with or without accents, comes once.
   - note: the note"
  [note]
  (->> (re-seq tag-form note)
       (map (comp text/lower second))
       (reduce (fn [{:keys [seen] :as found} tag]
                 (let [tag-key (words/plain tag)]
                   (if (seen tag-key)
                     found
                     (-> found
                         (update :seen conj tag-key)
                         (update :tags conj tag)))))
               {:seen #{} :tags []})
       :tags))

(defn has-tag?
  "Tells whether a note has a tag, whatever its case and accents.
   - wanted: the tag, without the mark
   - note: the note"
  [wanted note]
  (let [wanted-key (words/plain wanted)]
    (boolean (some #(= wanted-key (words/plain %)) (tags-of note)))))

(defn- add-tag
  [entry
   totals
   tag]
  (update totals
          (words/plain tag)
          (fn [known]
            (-> (or known (assoc summary/nothing :tag tag :count 0))
                (update :count inc)
                (summary/add entry)))))

(defn total-tags
  "Adds up the entries of each tag, from the largest total to the smallest. An
   entry with two tags counts in both, so the totals of the tags do not add up
   to the month.
   - entries: the entries"
  [entries]
  (->> entries
       (reduce (fn [totals entry]
                 (reduce (partial add-tag entry)
                         totals
                         (tags-of (:note entry))))
               {})
       vals
       (sort-by (fn [{:keys [tag income-cents expense-cents]}]
                  [(- (+ income-cents expense-cents)) tag]))
       vec))
