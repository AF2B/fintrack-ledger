(ns fintrack.ledger.store.plans
  "Keeps the purchases in installments."
  (:require
   [borba.railway :as railway]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.plan :as plan]
   [fintrack.ledger.store.change :as change]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.ledger.store.line :as line]
   [fintrack.result :as result]
   [fintrack.service.database :as database]))

(defn installments
  "Returns every installment, each plan in order.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (database/reading database
                    #(line/select %
                                  owner
                                  "AND plan_id IS NOT NULL
                                   ORDER BY plan_id, installment_number")))

(defn create!
  "Records the installments of a plan, in order. A repeated request records
   nothing.
   - database: the database
   - owner: who they belong to
   - request: names the request, when the caller can repeat it, and then the
     plan, or nil
   - parts: the installments, which only differ by amount and day"
  [database
   owner
   request
   parts]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      ;; What is in a closed month was recorded too.
      [recorded (entries/check-repeated
                 (when request
                   (line/select transaction
                                owner
                                "AND plan_id = $2 ORDER BY installment_number"
                                request))
                 parts)]
       (when (empty? recorded)
         (result/attempt
          [_ (change/check-place transaction owner (first parts))
           _ (change/check-open transaction owner (map entry/month-of parts))]
           (let [plan-id (or request
                             (database/value transaction ["SELECT uuidv7()"]))]
             (line/insert! transaction
                           owner
                           (map-indexed (fn [place part]
                                          (assoc part
                                                 :installment
                                                 {:plan-id plan-id
                                                  :number  (inc place)
                                                  :count   (count parts)}))
                                        parts)))))))))

(defn- open-installments
  "Returns the installments of a plan that are not in a closed month. There must
   be one."
  [transaction
   owner
   plan-id]
  (or (seq (line/select transaction
                        owner
                        "AND plan_id = $2 AND archive_id IS NULL
                         ORDER BY occurred_on, id"
                        plan-id))
      (railway/failure :not-found)))

(defn settle!
  "Pays today what is left of a plan, as plan/settle tells.
   - database: the database
   - owner: who it belongs to
   - plan-id: the identifier of the plan
   - today: today"
  [database
   owner
   plan-id
   today]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [open                   (open-installments transaction owner plan-id)
       _                      (change/check-open transaction
                                                 owner
                                                 [(calendar/month-of today)])
       {:keys [paid removed]} (plan/settle today open)]
       (database/execute! transaction
                          ["DELETE FROM transactions
                            WHERE owner_id = $1 AND id = ANY($2)"
                           owner
                           removed])
       (database/execute! transaction
                          ["UPDATE transactions
                            SET description = $3, amount_cents = $4,
                              occurred_on = $5, plan_id = NULL,
                              installment_number = NULL,
                              installment_count = NULL
                            WHERE owner_id = $1 AND id = $2"
                           owner
                           (:id paid)
                           (:description paid)
                           (:amount-cents paid)
                           (:date paid)])))))

(defn anticipate!
  "Pays today the next installment of a plan, as plan/anticipate tells.
   - database: the database
   - owner: who it belongs to
   - plan-id: the identifier of the plan
   - seen: how many installments the person saw ahead, or nil
   - today: today"
  [database
   owner
   plan-id
   seen
   today]
  (change/change!
   database
   owner
   (fn [transaction]
     (result/attempt
      [open (open-installments transaction owner plan-id)
       _    (change/check-open transaction owner [(calendar/month-of today)])
       one  (plan/anticipate today seen open)]
       (change/change-one! transaction
                           ["UPDATE transactions
                             SET description = $3, occurred_on = $4
                             WHERE owner_id = $1 AND id = $2"
                            owner
                            (:id one)
                            (:description one)
                            (:date one)])))))

(defn delete!
  "Removes the installments of a plan that are not in a closed month.
   - database: the database
   - owner: who it belongs to
   - plan-id: the identifier of the plan"
  [database
   owner
   plan-id]
  (change/change! database
                  owner
                  #(change/change-one! %
                                       ["DELETE FROM transactions
                                         WHERE owner_id = $1 AND plan_id = $2
                                           AND archive_id IS NULL"
                                        owner
                                        plan-id])))
