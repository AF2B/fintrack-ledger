(ns fintrack.ledger.scenario
  "What a person thinks about doing with their money.

   A scenario has how many :months to look at, with the current one, and what
   the person spends in a month besides installments and recurring entries, when
   it is not the usual, :living-cents. Its changes are:
   - :purchases, each one with its :shares, which are the monthly parts, and the
     :account that pays for it;
   - :monthly, money that starts to come in or to go out every month, with
     :direction, :amount-cents, :from and, when it ends, :until;
   - :recurring, another amount for a recurring entry, zero when it ends, with
     :id, :amount-cents and :from;
   - :settlements, which pay, or receive, today what is left of an installment
     plan, with :plan-id and :amount-cents, which may have a discount."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.plan :as plan]
   [fintrack.service.fields :as fields]))

(def ^:private max-months
  "How far ahead a simulation goes, with the current month."
  24)

(def ^:private max-changes 20)

(def ^:private amount (fields/default fields/integer 0))

(def ^:private purchase-draft
  (fields/object {:amount-cents amount
                  :installments (fields/default fields/integer 0)
                  :date         (fields/optional fields/date)
                  :account      (fields/optional check/link)}))

(def ^:private flow-draft
  (fields/object {:direction    (fields/optional fields/direction)
                  :amount-cents amount
                  :from         (fields/optional fields/month)
                  :until        (fields/optional fields/month)}))

(def ^:private change-draft
  (fields/object {:id           (fields/optional check/link)
                  :amount-cents amount
                  :from         (fields/optional fields/month)}))

(def ^:private settlement-draft
  (fields/object {:plan-id      (fields/optional check/link)
                  :amount-cents amount}))

(def draft
  "Reads a scenario."
  (fields/object
   {:months       (fields/default fields/integer 0)
    :living-cents (fields/optional fields/integer)
    :purchases    (fields/default (fields/many purchase-draft) [])
    :monthly      (fields/default (fields/many flow-draft) [])
    :recurring    (fields/default (fields/many change-draft) [])
    :settlements  (fields/default (fields/many settlement-draft) [])}))

(defn unchanged
  "Returns a scenario without any change: it is what already goes on.
   - months: how many months to look at"
  [months]
  {:months      months
   :purchases   []
   :monthly     []
   :recurring   []
   :settlements []})

(defn- amount-or-nothing?
  [cents]
  (or (zero? cents) (check/amount? cents)))

(defn- shares-of
  "Returns the monthly parts of a purchase, or nil when it is not valid. Nothing
   is bought before today."
  [today {:keys [amount-cents installments date]}]
  (when (and date
             (not (calendar/before? date today))
             (check/amount? amount-cents))
    (if (= 1 installments)
      [{:amount-cents amount-cents :date date}]
      (let [shares (plan/divide installments amount-cents date)]
        (when-not (railway/left? shares)
          shares)))))

(defn- flow?
  [{:keys [direction amount-cents from until]}]
  (and direction
       from
       (check/amount? amount-cents)
       (or (nil? until) (not (calendar/before? until from)))))

(defn- change?
  [{:keys [id amount-cents from]}]
  (and id from (amount-or-nothing? amount-cents)))

(defn- settlement?
  [{:keys [plan-id amount-cents]}]
  (and plan-id (check/amount? amount-cents)))

(defn check
  "Returns a scenario, or the failure with the invalid fields and items, such as
   purchases[1].
   - today: today: nothing is bought before it
   - written: what `draft` reads"
  [today written]
  (let [{:keys [months living-cents monthly recurring settlements]} written

        purchases (mapv #(assoc % :shares (shares-of today %))
                        (:purchases written))
        short?    #(<= (count %) max-changes)]
    (check/accept
     (concat [["months" (<= 1 months max-months)]
              ["living_cents" (or (nil? living-cents)
                                  (amount-or-nothing? living-cents))]
              ["purchases" (short? purchases)]
              ["monthly" (short? monthly)]
              ["recurring" (short? recurring)]
              ["settlements" (short? settlements)]]
             (check/place-rules "purchases" :shares purchases)
             (check/place-rules "monthly" flow? monthly)
             (check/place-rules "recurring" change? recurring)
             (check/place-rules "settlements" settlement? settlements))
     (assoc written
            :purchases
            (mapv #(select-keys % [:shares :account]) purchases)))))

(defn in-month?
  "Tells whether a month has the money of a monthly flow.
   - month: the month
   - flow: the flow"
  [month flow]
  (let [{:keys [from until]} flow]
    (and (not (calendar/before? month from))
         (or (nil? until) (not (calendar/after? month until))))))

(defn changed-amount
  "Returns the amount that a recurring entry has in a month, when a change
   already started, or nil. The months that already received the entry stay as
   they are.
   - scenario: the scenario
   - id: the identifier of the recurring entry
   - month: the month"
  [scenario
   id
   month]
  (->> (:recurring scenario)
       (filter #(and (= id (:id %))
                     (not (calendar/before? month (:from %)))))
       ;; Of two that start together, the last one that was written wins.
       (sort-by :from)
       last
       :amount-cents))

(defn pays?
  "Tells whether an entry is an installment ahead of the plan that a settlement
   pays. The one of the current month is paid on its own.
   - current: the current month
   - one: the entry
   - settlement: the settlement"
  [current
   one
   settlement]
  (and (not (:archived? one))
       (= (:plan-id settlement) (get-in one [:installment :plan-id]))
       (calendar/after? (entry/month-of one) current)))
