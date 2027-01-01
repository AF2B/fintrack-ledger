(ns fintrack.ledger.month
  "What a person sees about a month, and what a search finds in all of them."
  (:require
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.summary :as summary]
   [fintrack.ledger.tag :as tag]
   [fintrack.ledger.words :as words]
   [fintrack.text :as text]))

(def max-found
  "How many entries a search lists. The totals count all of them."
  200)

(def everything
  "The filter that accepts every entry.

   A filter tells which entries to list: a :text that the description or the
   note has, a :tag, a :category, a :direction, the days :from and :to, and an
   :account, which is :none for what is in no account. What it does not have
   accepts everything."
  {})

(defn accepting
  "Returns the function that tells whether an entry passes a filter.
   - wanted: the filter"
  [wanted]
  (let [{:keys [category direction from to account tag]} wanted

        part (words/plain (text/strip (:text wanted "")))]
    (every-pred
     #(or (nil? category) (= category (:category %)))
     #(or (nil? direction) (= direction (:direction %)))
     #(or (nil? from) (not (calendar/before? (:date %) from)))
     #(or (nil? to) (not (calendar/after? (:date %) to)))
     #(case account
        nil   true
        :none (nil? (:account %))
        (= account (:account %)))
     #(or (nil? tag) (tag/has-tag? tag (:note %)))
     #(or (str/blank? part)
          (str/includes? (words/plain (:description %)) part)
          (str/includes? (words/plain (:note %)) part)))))

(defn closed?
  "Tells whether a month is closed, from its entries: it is closed as a whole.
   - entries: every entry of the month"
  [entries]
  (boolean (some :archived? entries)))

(defn- running-balance
  "Returns the balance until the end of each day that has entries."
  [entries]
  (let [days (partition-by :date entries)]
    (mapv (fn [day balance]
            {:date (:date (first day)) :balance-cents balance})
          days
          (rest (reductions (fn [balance day]
                              (transduce (map entry/signed-amount)
                                         +
                                         balance
                                         day))
                            0
                            days)))))

(defn view
  "Returns everything about one month. The totals always describe the whole
   month, whatever the filter.
   - month: the month
   - wanted: the filter of the entries to list
   - entries: every entry of the month, sorted by day"
  [month
   wanted
   entries]
  {:month        month
   :closed?      (closed? entries)
   :transactions (filterv (accepting wanted) entries)
   :count        (count entries)
   :summary      (summary/summarize entries)
   :spending     (summary/ranking (summary/spending-of entries))
   :tags         (tag/total-tags entries)
   :balance      (running-balance entries)})

;; Searches

(def nothing-found
  "A search that found nothing. The latest :transactions are listed, up to
   `max-found`; the :count and the :totals have all of them."
  {:transactions [] :count 0 :totals summary/nothing})

(defn join
  "Joins the parts of a long search.
   - newest: what it found in the newest entries
   - oldest: what it found in the ones before them"
  [newest oldest]
  {:transactions (into [] (take max-found) (concat (:transactions newest)
                                                   (:transactions oldest)))
   :count        (+ (:count newest) (:count oldest))
   :totals       (merge-with + (:totals newest) (:totals oldest))})

(defn search
  "Finds the entries that a filter accepts.
   - wanted: the filter
   - entries: the entries, from the newest to the oldest"
  [wanted entries]
  (let [matches (filterv (accepting wanted) entries)]
    {:transactions (into [] (take max-found) matches)
     :count        (count matches)
     :totals       (summary/totals-of matches)}))

(defn shown
  "Returns a month, or what a search found, as the service tells it.
   - seen: what `view` or `search` returned"
  [seen]
  (let [{:keys [totals]} seen]
    (cond-> (update seen :transactions #(mapv entry/shown %))
      totals (-> (dissoc :totals)
                 (assoc :summary (summary/summary-of totals))))))
