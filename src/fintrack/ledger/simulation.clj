(ns fintrack.ledger.simulation
  "Compares what goes on with what would happen in a scenario.

   It starts from what is known:
   - :starting-cents, the balance of everything before the current month;
   - :entries, the ones of the simulated months;
   - :recurring, the recurring entries;
   - :living, what each month spent besides installments and recurring entries,
     from `living-months` before the current one;
   - :accounts, with their positions, the removed ones too;
   - :card-entries, the ones of the cards within card/window-of-any-card."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.forecast :as forecast]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.scenario :as scenario]
   [fintrack.ledger.summary :as summary]
   [fintrack.money :as money]))

(set! *warn-on-reflection* true)

(def living-months
  "How many months before the current one tell what a person usually spends."
  3)

(defn usual-living
  "Returns the average of what a person spent in the last `living-months`,
   besides installments and recurring entries. The months before their first one
   do not count.
   - current: the month that is going on, which does not count
   - spent: what each month spent"
  [current spent]
  (let [in-use (->> (range living-months 0 -1)
                    (map #(get spent (calendar/add-months current (- %)) 0))
                    (drop-while zero?))]
    (if (empty? in-use)
      0
      (Math/floorDiv (long (money/total in-use)) (long (count in-use))))))

;; What a month has

(defn- expense
  [amount]
  {:direction :expense :amount-cents amount})

(defn- purchases-in
  [month {:keys [purchases]}]
  (->> purchases
       (mapcat :shares)
       (filter #(= month (entry/month-of %)))
       (map (comp expense :amount-cents))))

(defn- living-in
  "Returns what a month still spends besides everything else. A closed month
   spends nothing else."
  [known
   current
   living
   month
   recorded]
  (cond
    (month/closed? recorded) []
    (= month current)        (let [spent (get (:living known) current 0)]
                               [(expense (max 0 (- living spent)))])
    :else                    [(expense living)]))

(defn- recorded-in
  "Returns what a month has in a scenario, besides purchases and what the person
   usually spends."
  [known
   current
   changes
   month
   recorded]
  (let [settlements (:settlements changes)
        settled?    (fn [one]
                      (some #(scenario/pays? current one %) settlements))
        ;; A plan is to pay or to receive.
        direction   (fn [settlement]
                      (or (->> (:entries known)
                               (filter #(scenario/pays? current % settlement))
                               first
                               :direction)
                          :expense))]
    (concat (remove settled? recorded)
            (map (fn [{:keys [id] :as one}]
                   (if-let [amount (scenario/changed-amount changes id month)]
                     (assoc one :amount-cents amount)
                     one))
                 (forecast/missing-from month recorded (:recurring known)))
            (filter #(scenario/in-month? month %) (:monthly changes))
            (when (= month current)
              (map #(assoc % :direction (direction %)) settlements)))))

(defn- outlook
  "Adds up the months of a scenario, and returns what their balance says: what
   is left of each month, rounded down to the cent, the smallest balance that
   one ends with, and the first one that ends below zero."
  [known
   current
   living
   changes]
  (let [recorded (entry/by-month (:entries known))
        totals   (fn [month]
                   (let [inside (recorded month)]
                     (summary/totals-of
                      (concat (recorded-in known current changes month inside)
                              (purchases-in month changes)
                              (living-in known current living month inside)))))
        size     (:months changes)
        ahead    (forecast/accumulate
                  (:starting-cents known)
                  (map (juxt identity totals)
                       (calendar/months-from current size)))
        months   (:months ahead)
        gained   (money/total (map (comp :balance-cents :summary) months))]
    (assoc ahead
           ;; Rounding down never says that more is left than there is.
           :average-cents (Math/floorDiv (long gained) (long size))
           :lowest-cents (reduce min (map :accumulated-cents months))
           :negative-month (->> months
                                (filter (comp neg? :accumulated-cents))
                                first
                                :month))))

(defn- card-outlooks
  "Returns the statements that the purchases make larger, by card and day."
  [today
   {:keys [accounts card-entries]}
   purchases]
  (for [{:keys [id] :as one} accounts

        :let  [statement-card (account/statement-card one)]
        :when statement-card

        :let  [here     #(filter (comp #{id} :account) %)
               recorded (map card/charge-of (here card-entries))
               added    (mapcat :shares (here purchases))
               with     #(card/statements statement-card today one %)]

        [before extra] (map vector (with recorded) (with added))

        :when (pos? (:count extra))]
    {:account       id
     :name          (:name one)
     :due-on        (:due-on before)
     :current-cents (:amount-cents before)
     :changed-cents (+ (:amount-cents before) (:amount-cents extra))}))

(defn- link-rules
  "Returns the rules of what the changes refer to."
  [known
   current
   {:keys [purchases recurring settlements]}]
  (let [account-ids   (into #{} (map :id) (:accounts known))
        recurring-ids (into #{} (map :id) (:recurring known))]
    (concat (check/place-rules "purchases"
                               #(or (nil? (:account %))
                                    (account-ids (:account %)))
                               purchases)
            (check/place-rules "recurring" (comp recurring-ids :id) recurring)
            (check/place-rules "settlements"
                               (fn [settlement]
                                 (some #(scenario/pays? current % settlement)
                                       (:entries known)))
                               settlements))))

(defn simulate
  "Compares the next months as they are, :current, with the ones of a scenario,
   :changed. Returns a failure with the changes that no longer apply, such as
   recurring[0]: the person does not have what the change refers to, or the plan
   that it settles has no installment ahead.
   - today: today
   - known: what is known
   - changes: the scenario"
  [today
   known
   changes]
  (let [current (calendar/month-of today)
        names   (check/failures (link-rules known current changes))]
    (if (seq names)
      (check/invalid names)
      (let [living (or (:living-cents changes)
                       (usual-living current (:living known)))]
        {:living-cents living
         :current      (outlook known
                                current
                                living
                                (scenario/unchanged (:months changes)))
         :changed      (outlook known current living changes)
         :cards        (vec (card-outlooks today
                                           known
                                           (:purchases changes)))}))))
