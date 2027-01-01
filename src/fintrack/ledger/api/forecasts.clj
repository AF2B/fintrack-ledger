(ns fintrack.ledger.api.forecasts
  "What is still to come: the next days, the next months and what would change
   them."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.allowance :as allowance]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.forecast :as forecast]
   [fintrack.ledger.scenario :as scenario]
   [fintrack.ledger.simulation :as simulation]
   [fintrack.ledger.store.accounts :as accounts]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.ledger.store.recurring :as recurring]
   [fintrack.money :as money]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

(defn- entries-of-cards
  "Reads what the statements of every credit card are made of. Most people have
   no card, and then nothing is read."
  [{:keys [database owner today]} known]
  (if-let [cards (seq (map :id (filter account/statement-card known)))]
    (entries/of-accounts database
                         owner
                         cards
                         (card/window-of-any-card today))
    []))

(defn- known-until
  "Reads what the months from the current one have, and what every look ahead
   starts from.
   - whose: a map of the :database, the :owner and :today
   - end: the last month"
  [{:keys [database owner today] :as whose} end]
  (let [current (calendar/month-of today)
        known   (accounts/accounts database owner today)]
    {:starting-cents (entries/balance-before database owner current)
     :entries        (entries/of-months database owner current end)
     :recurring      (recurring/recurring database owner)
     :accounts       known
     :card-entries   (entries-of-cards whose known)}))

(defmethod registry/handler :ledger.month/forecast
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner]}]
     (let [start (calendar/month-of (common/today clock))
           end   (calendar/add-months start (dec forecast/forecast-months))]
       (http/ok (forecast/forecast
                 (entries/balance-before database owner start)
                 start
                 (entries/of-months database owner start end)
                 (recurring/recurring database owner)))))))

;; It records nothing: it is a POST because of the size of a scenario.
(defmethod registry/handler :ledger.month/simulation
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (let [today   (common/today clock)
           current (calendar/month-of today)
           whose   {:database database :owner owner :today today}]
       (result/attempt
        [written (http/body request scenario/draft)
         changes (scenario/check today written)
         answer  (simulation/simulate
                  today
                  (assoc (known-until whose
                                      (calendar/add-months
                                       current
                                       (dec (:months changes))))
                         :living
                         (entries/living-cost
                          database
                          owner
                          (calendar/add-months current
                                               (- simulation/living-months))
                          current))
                  changes)]
         (http/ok answer))))))

(defmethod registry/handler :ledger.entry/upcoming
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner]}]
     (let [today (common/today clock)
           known (known-until {:database database :owner owner :today today}
                              (calendar/month-of
                               (forecast/upcoming-end today)))]
       (http/ok {:days       forecast/upcoming-days
                 :expenses   (forecast/upcoming today
                                                (:entries known)
                                                (:recurring known)
                                                (:accounts known))
                 :statements (forecast/upcoming-statements
                              today
                              (:accounts known)
                              (:card-entries known))})))))

(defn- reserved-amount
  "Accepts what a person puts aside."
  [amount]
  (if (<= 0 amount money/max-amount)
    amount
    (check/invalid ["reserved_cents"])))

(defmethod registry/handler :ledger.entry/allowance
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (let [today (common/today clock)
           end   (allowance/last-day today)]
       (result/attempt
        [{:keys [reserved-cents]} (http/query
                                   request
                                   {:reserved-cents (fields/default
                                                     fields/whole-text
                                                     0)})
         reserved                 (reserved-amount reserved-cents)]
         (http/ok
          (allowance/allow
           today
           (assoc (known-until {:database database :owner owner :today today}
                               (calendar/month-of end))
                  :transfers (accounts/transfers-between database
                                                         owner
                                                         today
                                                         end)
                  :reserved-cents reserved))))))))
