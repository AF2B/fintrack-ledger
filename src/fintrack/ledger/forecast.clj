(ns fintrack.ledger.forecast
  "What the next months and days have, when nothing else happens."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.recurring :as recurring]
   [fintrack.ledger.summary :as summary]))

(def forecast-months
  "How many months a forecast has, with the current one."
  6)

(def upcoming-days
  "How many days ahead a person sees what is due."
  7)

;; What a month has

(defn- identity-of
  "Returns what tells whether a recurring entry was already recorded: neither
   the note nor the account, which entry/maybe-same-account? compares."
  [one]
  [(:description one)
   (:category one)
   (:direction one)
   (:amount-cents one)
   (:date one)])

(defn missing-from
  "Returns the recurring entries that a month does not have yet. A closed month
   receives nothing else.
   - month: the month
   - recorded: every entry of the month
   - repeating: the recurring entries"
  [month
   recorded
   repeating]
  (if (month/closed? recorded)
    []
    (let [accounts  (reduce (fn [found one]
                              (update found
                                      (identity-of one)
                                      (fnil conj [])
                                      (:account one)))
                            {}
                            recorded)
          recorded? (fn [one]
                      (let [wanted (recurring/entry-in month one)]
                        (some #(entry/maybe-same-account? (:account wanted) %)
                              (accounts (identity-of wanted)))))]
      (filterv #(and (recurring/expected-in? month %)
                     (not (recorded? %)))
               repeating))))

(defn expected-in
  "Returns the entries that a month has, and then the ones that it is about to
   have. Each one tells in :recorded? whether it is there, or whether only the
   recurring entry exists.
   - month: the month
   - recorded: every entry of the month
   - repeating: the recurring entries"
  [month
   recorded
   repeating]
  (into (mapv #(assoc (entry/unrecorded %) :recorded? true) recorded)
        (map #(assoc (recurring/entry-in month %) :recorded? false))
        (missing-from month recorded repeating)))

;; Balance of the next months

(defn accumulate
  "Accumulates the balance of months that follow each other. Returns :months,
   each one with its :month, its :summary and the :accumulated-cents until its
   end.
   - starting: the balance of everything before the first month
   - totals: pairs of each month and its totals"
  [starting totals]
  (let [summaries (map (comp summary/summary-of second) totals)
        balances  (rest (reductions + starting (map :balance-cents summaries)))]
    {:starting-cents starting
     :months         (mapv (fn [[month _] one balance]
                             {:month             month
                              :summary           one
                              :accumulated-cents balance})
                           totals
                           summaries
                           balances)}))

(defn forecast
  "Returns the balance that the next months end with: only what is recorded or
   repeats every month counts.
   - starting: the balance of everything before the first month
   - start: the first month
   - entries: every entry of the months
   - repeating: the recurring entries"
  [starting
   start
   entries
   repeating]
  (let [recorded (entry/by-month entries)]
    (accumulate starting
                (map (fn [month]
                       [month
                        (summary/totals-of
                         (expected-in month (recorded month) repeating))])
                     (calendar/months-from start forecast-months)))))

;; Next days

(defn upcoming-end
  "Returns the last of the next days.
   - today: today"
  [today]
  (or (calendar/accepted (calendar/add-days today upcoming-days))
      today))

(defn months-until
  "Returns the months from one to another, both included.
   - start: the first one
   - end: the last one"
  [start end]
  (calendar/months-from start (inc (calendar/months-between start end))))

(defn upcoming
  "Returns the expenses of the next days, by day. What goes to a credit card is
   left out: a person pays the statement, as `upcoming-statements` tells.
   - today: today
   - entries: every entry of the months of these days
   - repeating: the recurring entries
   - accounts: the accounts"
  [today
   entries
   repeating
   accounts]
  (let [end      (upcoming-end today)
        recorded (entry/by-month entries)
        cards    (into #{}
                       (comp (filter account/statement-card) (map :id))
                       accounts)
        due?     (fn [{:keys [direction account date]}]
                   (and (= :expense direction)
                        (not (contains? cards account))
                        (not (calendar/before? date today))
                        (not (calendar/after? date end))))]
    (->> (months-until (calendar/month-of today) (calendar/month-of end))
         (mapcat #(expected-in % (recorded %) repeating))
         (filter due?)
         (sort-by (juxt :date :description))
         vec)))

(defn upcoming-statements
  "Returns the closed statements that still need a payment and are due in the
   next days, by day. An overdue one stays until it is paid or is too old for
   card/statements. What the card already owed when it was registered has no due
   day: only its statements tell it.
   - today: today
   - accounts: the accounts with their positions
   - entries: every entry of the cards within card/window-of-any-card, in any
     order"
  [today
   accounts
   entries]
  (let [by-account (group-by :account entries)
        end        (upcoming-end today)]
    (->> (for [{:keys [id initial-cents] :as one} accounts

               :let  [statement-card (account/statement-card one)]
               :when statement-card

               {:keys [due-on remaining-cents carried-cents]}
               (card/statements statement-card
                                today
                                one
                                (map card/charge-of (by-account id)))

               :let  [remaining (+ remaining-cents
                                   (max 0
                                        (+ carried-cents
                                           (min 0 initial-cents))))]
               :when (and (pos? remaining)
                          (not (calendar/after? due-on end)))]
           {:account         id
            :name            (:name one)
            :due-on          due-on
            :remaining-cents remaining
            :overdue?        (calendar/before? due-on today)})
         (sort-by (juxt :due-on :name))
         vec)))
