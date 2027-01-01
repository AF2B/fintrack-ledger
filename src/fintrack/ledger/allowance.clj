(ns fintrack.ledger.allowance
  "How much a person can spend today without any of the next days going below
   zero."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.forecast :as forecast]
   [fintrack.money :as money]))

(def ^:private longest-days
  "How many days count, at most. Every month has its income and its bills once
   in them."
  31)

(defn- days-after
  [today days]
  (or (calendar/accepted (calendar/add-days today days))
      today))

(defn last-day
  "Returns the last day that may count.
   - today: today"
  [today]
  (days-after today (dec longest-days)))

(defn- expected-until-the-end
  "Returns what the months have and are about to have, until the last day that
   may count."
  [today {:keys [entries recurring]}]
  (let [end      (last-day today)
        recorded (entry/by-month entries)]
    (->> (forecast/months-until (calendar/month-of today)
                                (calendar/month-of end))
         (mapcat #(forecast/expected-in % (recorded %) recurring))
         (remove #(calendar/after? (:date %) end)))))

(defn- cash-on
  "Returns what the person has today, without the credit cards: what they owe is
   in the statements."
  [today
   {:keys [starting-cents entries]}
   cards]
  (- (+ starting-cents
        (->> entries
             (remove #(calendar/after? (:date %) today))
             (map entry/signed-amount)
             money/total))
     (money/total (map :balance-cents cards))))

(defn- income-after
  "Returns the largest income after today. Among equal ones, the first to come."
  [today expected]
  (->> expected
       (filter #(and (= :income (:direction %))
                     (calendar/after? (:date %) today)))
       (sort-by (juxt (comp - :amount-cents) :date))
       first))

(defn- late?
  "Tells whether an income should be here, and nobody recorded it."
  [today {:keys [recorded? direction date]}]
  (and (not recorded?)
       (= :income direction)
       (not (calendar/after? date today))))

(defn- latest
  [one other]
  (if (calendar/after? one other) one other))

(defn- planned
  "Returns what an entry still changes, or nil. An expense that the month is
   waiting for since an earlier day is about to happen; a recorded entry is
   already in the balance."
  [today {:keys [recorded? date description] :as expected}]
  (when-not (or (late? today expected)
                (and recorded? (not (calendar/after? date today))))
    {:date         (latest today date)
     :description  description
     :cause        :entry
     :change-cents (entry/signed-amount expected)
     :recorded?    recorded?}))

(defn- transferred
  "Returns what a transfer changes outside of the credit cards: nothing, unless
   it pays one of them or takes money from it."
  [card-names {:keys [from to date amount-cents]}]
  (let [payer    (card-names from)
        receiver (card-names to)
        movement (fn [card-name change]
                   {:date         date
                    :description  card-name
                    :cause        :transfer
                    :change-cents change
                    :recorded?    true})]
    (cond
      (and receiver (not payer)) (movement receiver (- amount-cents))
      (and payer (not receiver)) (movement payer amount-cents))))

(defn- statements-of
  "Returns what a credit card asks for on the next days. An entry that is still
   to be recorded is already a part of its statement.
   - today: today
   - recorded: the entries of every card
   - expected: what the next days have on the cards
   - one: the card"
  [today
   recorded
   expected
   {:keys [id initial-cents] :as one}]
  (let [here     (fn [entries]
                   (filter #(= id (:account %)) entries))
        awaited  (map card/charge-of (here (remove :recorded? expected)))
        ;; The balance of the bank does not have what nobody recorded yet.
        unseen   (->> awaited
                      (remove #(calendar/after? (:date %) today))
                      (map :amount-cents)
                      money/total)
        position (update one :balance-cents - unseen)]
    (for [{:keys [on amount-cents]}
          (card/dues (account/statement-card one)
                     today
                     position
                     initial-cents
                     (concat (map card/charge-of (here recorded)) awaited))

          :when (pos? amount-cents)]
      {:date         (latest today on)
       :description  (:name one)
       :cause        :statement
       :change-cents (- amount-cents)
       :recorded?    true})))

(defn- lowest-of
  "Returns the least money that a day ends with, and the first day that has it."
  [today
   cash
   movements]
  (let [by-day (reduce (fn [found {:keys [date change-cents]}]
                         (update found date (fnil + 0) change-cents))
                       (sorted-map today 0)
                       movements)]
    (->> (map vector
              (rest (reductions + cash (vals by-day)))
              (keys by-day))
         sort
         first)))

(defn allow
  "Finds the largest amount that leaves every day at zero or more, until the day
   before the largest income of the next days. A small income on the way counts
   on its day, and does not end the wait: it would hide the bills that come
   after it.

   Returns the amount with the whole account behind it:
   - :missing-cents, how far below zero the tightest day goes when nothing is
     spent;
   - :cash-cents, what the person has today outside of the credit cards;
   - :until, the last day that counts, and :tightest-day, the one with the least
     money;
   - :income, the money that ends the wait, or nil, and the :late income that
     the month should already have. Neither counts: nobody can spend what did
     not arrive;
   - :movements, everything that changes the money until the last day, by day.
     The :cause is an :entry, the :statement of a credit card or a :transfer
     with one.
   - today: today
   - known: the :starting-cents before the current month, the accounts included;
     the :entries from the current month to the one of `last-day`; the
     :recurring ones; the :accounts with their positions; the :card-entries
     within card/window-of-any-card; the :transfers after today, until
     `last-day`; and :reserved-cents, what the person wants to put aside"
  [today known]
  (let [{:keys [reserved-cents accounts card-entries transfers]} known

        expected   (expected-until-the-end today known)
        cards      (filter account/statement-card accounts)
        card-names (into {} (map (juxt :id :name)) cards)
        on-card?   (comp some? card-names :account)
        awaited    (filter on-card? expected)
        outside    (remove on-card? expected)
        income     (income-after today outside)
        end        (if income
                     (days-after (:date income) -1)
                     (last-day today))
        movements  (->> (concat (keep #(planned today %) outside)
                                (keep #(transferred card-names %) transfers)
                                (mapcat #(statements-of today
                                                        card-entries
                                                        awaited
                                                        %)
                                        cards))
                        (remove #(calendar/after? (:date %) end))
                        (sort-by (juxt :date :description))
                        vec)
        cash       (cash-on today known cards)

        [lowest tightest] (lowest-of today cash movements)

        free       (- lowest reserved-cents)]
    {:amount-cents   (max 0 free)
     :missing-cents  (max 0 (- free))
     :cash-cents     cash
     :reserved-cents reserved-cents
     :until          end
     :tightest-day   tightest
     :income         income
     :late           (filterv #(late? today %) outside)
     :movements      movements}))
