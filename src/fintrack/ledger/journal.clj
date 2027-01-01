(ns fintrack.ledger.journal
  "How the entries were at another instant, and what changed since then.

   The past is what changed after an instant: the :existing entries, as they
   were then, and the identifiers of the :absent ones, which did not exist yet.

   A difference is an entry on both sides of a change: its :id, and what it was
   :before and :after. It has nothing where it did not exist."
  (:require
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.month :as month]))

(defn as-of
  "Returns the entries at an instant, by identifier.
   - past: what changed after it
   - now: the entries of now, by identifier"
  [past now]
  (let [{:keys [existing absent]} past]
    (into (reduce dissoc now absent)
          (map (juxt :id identity))
          existing)))

(defn- sides-of
  [{:keys [before after]}]
  (remove nil? [before after]))

(defn difference-of
  "Returns the difference between two sides of an entry, or nil when they are
   the same.
   - id: the identifier of the entry
   - old: the entry before, or nil
   - new-one: the entry after, or nil"
  [id
   old
   new-one]
  (let [before (some-> old entry/unrecorded)
        after  (some-> new-one entry/unrecorded)]
    (when (not= before after)
      (entry/present {:id id :before before :after after}))))

(defn compare-instants
  "Compares a month at two instants: how it was :before, its summary :after, and
   the :differences between them. An entry that went to another month is a
   difference of both.
   - known-since: the first day that the journal knows
   - month: the month
   - current: the entries of the month now, and the ones of any month that
     changed since the first instant
   - past-first: the past of the first instant
   - past-second: the past of the second one"
  [known-since
   month
   current
   past-first
   past-second]
  (let [now      (into {} (map (juxt :id identity)) current)
        old      (as-of past-first now)
        recent   (as-of past-second now)
        inside?  #(= month (entry/month-of %))
        view-of  (fn [entries]
                   (->> (vals entries)
                        (filter inside?)
                        (sort-by (juxt :date (comp str :id)))
                        (month/view month month/everything)))
        day-of   (juxt (comp :date first sides-of) (comp str :id))]
    {:known-since known-since
     :before      (month/shown (view-of old))
     :after       (:summary (view-of recent))
     :differences (->> (keys (merge old recent))
                       (keep #(difference-of % (old %) (recent %)))
                       (filter #(some inside? (sides-of %)))
                       (sort-by day-of)
                       vec)}))

(defn page-of
  "Returns a page of the actions of a person, which are everything that they
   changed at once, with the place to ask for the older ones, :next, when there
   are any. The :place of an action grows from one to the next.
   - size: how many actions a page has
   - known-since: the first day that the journal knows
   - found: the actions, the newest first, with one more than the page has when
     there are older ones"
  [size
   known-since
   found]
  (let [[page older] (split-at size found)]
    (cond-> {:known-since known-since
             :actions     (mapv #(dissoc % :place) page)}
      (seq older) (assoc :next (:place (last page))))))
