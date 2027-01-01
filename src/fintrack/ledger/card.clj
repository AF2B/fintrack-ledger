(ns fintrack.ledger.card
  "Credit cards and their statements.

   A card is a map of :closing-day and :due-day; a shorter month uses its last
   day. The position of an account is what it has today, :balance-cents, and
   what the transfers of the next days bring, :scheduled-cents. A charge is what
   a purchase adds to a statement, or a refund takes from it, on a :date."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.month :as month]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]))

(def ^:private past-statements
  "How many closed statements a person still checks."
  2)

(def ^:private future-statements
  "How many statements ahead show where the next installments fall."
  3)

(def draft
  "Reads what a person writes about a card."
  (fields/object {:closing-day (fields/default fields/integer 0)
                  :due-day     (fields/default fields/integer 0)}))

(defn failures
  "Returns the names of the fields of a card that are not valid.
   - card: the card"
  [card]
  (let [{:keys [closing-day due-day]} card]
    (check/failures [["closing_day" (<= 1 closing-day 31)]
                     ["due_day" (<= 1 due-day 31)]])))

(defn charge-of
  "Returns the charge of an entry of a card.
   - one: the entry"
  [one]
  {:date (:date one) :amount-cents (- (entry/signed-amount one))})

(defn- closing-of
  "Returns the month in which the statement of a purchase closes. A purchase on
   the closing day goes to the next one."
  [{:keys [closing-day]} day]
  (let [own-month (calendar/month-of day)]
    (if (calendar/before? day (calendar/day-in own-month closing-day))
      own-month
      (calendar/add-months own-month 1))))

(defn- due-date
  "A statement is due in the month it closes, or in the next one when the due
   day comes first."
  [{:keys [closing-day due-day]} closing]
  (if (> due-day closing-day)
    (calendar/day-in closing due-day)
    (calendar/day-in (calendar/add-months closing 1) due-day)))

(defn- positive
  [amount]
  (max 0 amount))

(defn- share
  "Splits what is owed among the closed statements, from the newest to the
   oldest: the oldest is the first one that a payment covers. What does not fit
   in any of them is older than all.
   - debt: what is owed today
   - scheduled: the payments of the next days
   - closed: the closed statements, from the oldest to the newest"
  [debt
   scheduled
   closed]
  (let [[older others]
        (reduce (fn [[owed done] statement]
                  (let [amount    (positive (:amount-cents statement))
                        remaining (min amount (positive (- owed scheduled)))
                        covered   (- (min amount (positive owed)) remaining)]
                    [(- owed (:amount-cents statement))
                     (conj done (assoc statement
                                       :remaining-cents remaining
                                       :scheduled-cents covered))]))
                [debt ()]
                (reverse closed))]
    (cons (assoc (first others) :carried-cents (positive (- older scheduled)))
          (rest others))))

(defn statements
  "Returns the last closed statements, the open one and the next ones.

   Each one has :closes-on, the first day whose purchases go to the next one,
   :due-on, :count, :amount-cents, negative when the refunds are larger than the
   purchases, :closed?, and what a person still has to pay:
   - :remaining-cents is what a closed one still needs, and zero for the others.
     What the card receives pays the oldest statement first;
   - :scheduled-cents is what a payment of the next days covers. The remaining
     does not have it, so that nobody pays the same statement twice;
   - :carried-cents is what is still owed from before the first statement of the
     list, which has it: a payment covers it before anything else;
   - :payable-cents is the remaining with the carried.
   - card: the card
   - today: the day that tells which statement is open
   - position: what the card has, negative when it is owed
   - charges: every charge of the card within its `window`, in any order"
  [card
   today
   position
   charges]
  (let [open-month (closing-of card today)
        start      (calendar/add-months open-month (- past-statements))
        by-closing (group-by #(closing-of card (:date %)) charges)
        statement  (fn [closing]
                     (let [closes-on (calendar/day-in closing
                                                      (:closing-day card))
                           inside    (by-closing closing)]
                       {:closes-on       closes-on
                        :due-on          (due-date card closing)
                        :count           (count inside)
                        :amount-cents    (money/total (map :amount-cents
                                                           inside))
                        :closed?         (not (calendar/after? closes-on today))
                        :remaining-cents 0
                        :scheduled-cents 0
                        :carried-cents   0}))
        all        (mapv statement
                         (calendar/months-from
                          start
                          (+ past-statements 1 future-statements)))
        open       (->> (by-closing open-month)
                        (remove #(calendar/after? (:date %) today))
                        (map :amount-cents)
                        money/total)
        debt       (- (+ (:balance-cents position) open))]
    (mapv #(assoc %
                  :payable-cents
                  (+ (:remaining-cents %) (:carried-cents %)))
          (concat (share debt
                         (:scheduled-cents position)
                         (subvec all 0 past-statements))
                  (subvec all past-statements)))))

(defn dues
  "Returns what is still to be paid on the due day of each statement, as maps of
   :on and :amount-cents, the closed ones first. A refund and a payment that
   came early are taken from the next statements.

   What the card already owed when it was registered has no due day, and is left
   out.
   - card: the card
   - today: the day that tells which statement is open
   - position: what the card has
   - initial: what the card started with, negative when it was already owed
   - charges: every charge of the card within its `window`, in any order"
  [card
   today
   position
   initial
   charges]
  (let [[closed others] (split-with :closed?
                                    (statements card today position charges))
        ahead           (fn [{:keys [closes-on]}]
                          (->> charges
                               (filter #(and (calendar/after? (:date %) today)
                                             (= (calendar/month-of closes-on)
                                                (closing-of card (:date %)))))
                               (map :amount-cents)
                               money/total))
        ;; What is owed once each statement closes, when nothing else is paid.
        owed-after      (rest (reductions + (- (+ (:balance-cents position)
                                                  (:scheduled-cents position)))
                                          (map ahead others)))
        open-dues       (reduce (fn [[paid found] [owed statement]]
                                  (let [amount (positive (- owed paid))]
                                    [(+ paid amount)
                                     (conj found
                                           {:on           (:due-on statement)
                                            :amount-cents amount})]))
                                [(money/total (map :payable-cents closed)) []]
                                (map vector owed-after others))]
    (into (mapv (fn [{:keys [due-on remaining-cents carried-cents]}]
                  {:on           due-on
                   :amount-cents (+ remaining-cents
                                    (positive (+ carried-cents
                                                 (min 0 initial))))})
                closed)
          (second open-dues))))

(defn statement-entries
  "Returns what is in the statement that closes on a day, as a search returns
   it, or the failure when none closes then.
   - card: the card
   - closes-on: when the statement closes
   - entries: every entry of the card in the month of that day and in the one
     before, sorted by day"
  [card
   closes-on
   entries]
  (let [closing (calendar/month-of closes-on)]
    (if (= closes-on (calendar/day-in closing (:closing-day card)))
      (month/search month/everything
                    (->> entries
                         (filter #(= closing (closing-of card (:date %))))
                         reverse))
      (railway/failure :not-found))))

(defn- window-around
  "The oldest statement starts in the month before the one it closes in."
  [open-month]
  [(calendar/add-months open-month (- (inc past-statements)))
   (calendar/add-months open-month future-statements)])

(defn window
  "Returns the first and the last month that have the entries of `statements`.
   - card: the card
   - today: the day that tells which statement is open"
  [card today]
  (window-around (closing-of card today)))

(defn window-of-any-card
  "Returns the months that have the entries of the statements of any card: the
   open one closes in this month or in the next one.
   - today: the day that tells which statement is open"
  [today]
  (let [this-month (calendar/month-of today)]
    [(first (window-around this-month))
     (second (window-around (calendar/add-months this-month 1)))]))
