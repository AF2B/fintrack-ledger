(ns fintrack.ledger.journal-test
  (:require
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.journal :as journal]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.sample :as sample]))

(def ^:private known-since (sample/date "2026-01-01"))
(def ^:private april (sample/month "2026-04"))

(deftest a-page-tells-where-the-older-actions-are
  (let [actions (map #(hash-map :place % :created %) [9 7 4])]
    (is (= {:known-since known-since
            :actions     [{:created 9} {:created 7}]
            :next        7}
           (journal/page-of 2 known-since actions)))
    (is (nil? (:next (journal/page-of 3 known-since actions))))))

;; A step is the number of an entry and what it becomes, or nil when it is
;; removed. A state has every entry, by identifier.

(def ^:private steps-of-entries
  (gen/vector
   (gen/tuple (gen/choose 1 4)
              (gen/one-of
               [(gen/return nil)
                (gen/fmap (fn [[amount day]]
                            (sample/spent "x" "outro" amount day))
                          (gen/tuple (gen/choose 1 3)
                                     (gen/elements ["2026-03-31"
                                                    "2026-04-01"
                                                    "2026-04-30"
                                                    "2026-05-01"])))]))
   0
   30))

(defn- after-step
  [state [number one]]
  (if one
    (assoc state (sample/id number) (sample/recorded one number))
    (dissoc state (sample/id number))))

(defn- states-of
  "Returns every state, from the empty one to the last."
  [steps]
  (vec (reductions after-step {} steps)))

(defn- past-from
  "Returns what the database keeps: the first change of each entry after a
   place."
  [place steps]
  (let [changes (->> (map (fn [[number] state]
                            [(sample/id number) (state (sample/id number))])
                          steps
                          (states-of steps))
                     (drop place)
                     reverse
                     (into {}))]
    {:existing (remove nil? (vals changes))
     :absent   (keys (filter (comp nil? val) changes))}))

(check/defspec the-entries-of-any-instant-come-back sample/tries
  (prop/for-all
   [[steps place] (gen/bind steps-of-entries
                            #(gen/tuple (gen/return %)
                                        (gen/choose 0 (count %))))]
    (let [states (states-of steps)]
      (= (states place)
         (journal/as-of (past-from place steps) (peek states))))))

(defn- in-april
  [state]
  (into {} (filter #(= april (entry/month-of (val %)))) state))

(defn- view-of
  [state]
  (->> (vals (in-april state))
       (sort-by (juxt :date (comp str :id)))
       (month/view april month/everything)))

(defn- followed
  "Returns the entries of April after a difference."
  [known {:keys [id after]}]
  (if (and after (= april (entry/month-of after)))
    (assoc known id after)
    (dissoc known id)))

(check/defspec the-differences-turn-a-month-into-the-later-one sample/tries
  (prop/for-all
   [[steps start end]
    (gen/let [steps steps-of-entries
              start (gen/choose 0 (count steps))
              end   (gen/choose start (count steps))]
      [steps start end])]
    (let [states    (states-of steps)
          found     (journal/compare-instants known-since
                                              april
                                              (vals (peek states))
                                              (past-from start steps)
                                              (past-from end steps))
          entries   #(update-vals (in-april (states %)) entry/unrecorded)]
      (and (= (month/shown (view-of (states start))) (:before found))
           (= (:summary (view-of (states end))) (:after found))
           (= (entries end)
              (reduce followed (entries start) (:differences found)))))))
