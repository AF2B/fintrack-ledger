(ns fintrack.ledger.plan
  "Installment plans: a purchase divided into monthly entries. The :installment
   of an entry has its :plan-id, its :number and the :count of the plan."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.money :as money]
   [fintrack.result :as result]))

(def ^:private min-parts 2)
(def ^:private max-parts 120)

(def ^:private soon-months
  "How many months ahead the short-term commitment looks."
  3)

(def ^:private settled-mark " [QUITADO]")
(def ^:private anticipated-mark " [ANTECIPADA]")

;; Dividing

(defn divide
  "Divides an amount into monthly parts that add up to it, as maps of
   :amount-cents and :date, or returns the failure with the invalid field.
   - parts: how many of them, from 2 to 120
   - amount: the amount in cents
   - start: the day of the first one"
  [parts
   amount
   start]
  (if-not (<= min-parts parts max-parts)
    (check/invalid ["installments"])
    (let [amounts (money/split amount parts)
          dates   (map #(calendar/add-months-to-date start %) (range parts))]
      (cond
        (nil? amounts)                        (check/invalid ["amount_cents"])
        (not-every? calendar/accepted dates)  (check/invalid ["date"])
        :else                                 (mapv (fn [part day]
                                                      {:amount-cents part
                                                       :date         day})
                                                    amounts
                                                    dates)))))

(defn installments
  "Divides an entry into monthly ones that add up to its amount, or returns the
   failure with the invalid field.
   - parts: how many of them
   - one: the entry"
  [parts one]
  (result/attempt [shares (divide parts (:amount-cents one) (:date one))]
    (mapv #(merge one %) shares)))

;; Open plans

(defn- ahead?
  "Tells whether an installment is still to be paid. What is in a closed month
   no longer changes."
  [current one]
  (and (not (:archived? one))
       (calendar/after? (entry/month-of one) current)))

(defn- ahead-of
  "Returns the installments that are still to be paid, by day."
  [current members]
  (sort-by :date (filter #(ahead? current %) members)))

(defn- total-of
  [entries]
  (money/total (map :amount-cents entries)))

(defn- deleted-after
  "Returns how many installments past the next one a person deleted: they were
   neither paid nor are they ahead."
  [place members]
  (let [later (filter #(> (get-in % [:installment :number]) (:number place))
                      members)]
    (max 0 (- (:count place) (:number place) (count later)))))

(defn- open-plan
  "Returns a plan with its installments :ahead, or nil when it has none."
  [current members]
  (when-let [[following :as ahead] (seq (ahead-of current members))]
    (let [{:keys [plan-id] :as place} (:installment following)

          remaining (count ahead)]
      (entry/present
       {:id                plan-id
        :description       (:description following)
        :category          (:category following)
        :total-cents       (total-of members)
        :count             (:count place)
        :paid-count        (max 0 (- (:count place)
                                     remaining
                                     (deleted-after place members)))
        :remaining-count   remaining
        :remaining-cents   (total-of ahead)
        :next-month        (entry/month-of following)
        :next-amount-cents (:amount-cents following)
        :account           (:account following)
        :ahead             ahead}))))

(defn open-plans
  "Groups installments into the :plans that still have a future one, and tells
   how much of the future their expenses already take.
   - today: the installments of later months are still to be paid
   - entries: every installment of the owner, in any order"
  [today entries]
  (let [current (calendar/month-of today)
        soon    (calendar/add-months current soon-months)
        open    (->> entries
                     (filter :installment)
                     (group-by #(get-in % [:installment :plan-id]))
                     vals
                     (keep #(open-plan current %))
                     (sort-by (juxt :description (comp str :id))))
        ;; Money to receive commits nothing.
        owed    (filter #(= :expense (:direction %)) (mapcat :ahead open))]
    {:plans                (mapv #(dissoc % :ahead) open)
     :committed-cents      (total-of owed)
     :committed-soon-cents (->> owed
                                (remove #(calendar/after? (entry/month-of %)
                                                          soon))
                                total-of)
     :soon-months          soon-months}))

;; Paying before the time

(defn- moved
  "Returns the same entry on another day, with a mark that tells why."
  [one
   mark
   today]
  (assoc one
         :description (entry/marked (:description one) mark)
         :date today))

(defn settle
  "Pays today everything that is left of a plan, in one entry: the installment
   of the current month, or else the next one. Returns the :paid entry, which
   replaces the one with the same identifier, and the identifiers of the
   :removed ones, whose amount went into it, or a failure.
   - today: today
   - members: the installments of the plan"
  [today members]
  (let [current (calendar/month-of today)
        ahead   (ahead-of current members)]
    (if (empty? ahead)
      (railway/failure :nothing-ahead)
      (let [now    (first (filter #(= current (entry/month-of %)) members))
            paid   (or now (first ahead))
            later  (if now ahead (rest ahead))
            amount (total-of (cons paid later))]
        ;; A person may have raised the installments one by one.
        (if (check/amount? amount)
          {:paid    (-> (moved paid settled-mark today)
                        (assoc :amount-cents amount)
                        (dissoc :installment))
           :removed (mapv :id later)}
          (check/invalid ["amount_cents"]))))))

(defn anticipate
  "Moves the next installment of a plan to today, and returns it, or a failure.
   - today: today
   - seen: how many installments ahead the person was looking at, so that a
     repeated request does not move another one, or nil
   - members: the installments of the plan"
  [today
   seen
   members]
  (let [ahead (ahead-of (calendar/month-of today) members)]
    (cond
      (empty? ahead)
      (railway/failure :nothing-ahead)

      (and seen (not= seen (count ahead)))
      (railway/failure :plan-changed)

      :else
      (moved (first ahead) anticipated-mark today))))
