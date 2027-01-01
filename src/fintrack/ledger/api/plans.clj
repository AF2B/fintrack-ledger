(ns fintrack.ledger.api.plans
  "Installment plans, and the entries that repeat every month."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.plan :as plan]
   [fintrack.ledger.recurring :as recurring]
   [fintrack.ledger.store.plans :as plans]
   [fintrack.ledger.store.recurring :as store]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

;; Installment plans

(def ^:private new-plan
  "An entry whose amount is the total of a plan."
  (fields/object (assoc entry/fields
                        :installments
                        (fields/default fields/integer 0))))

(defmethod registry/handler :ledger.plan/list
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (plan/open-plans (common/today clock)
                               (plans/installments database owner))))))

(defmethod registry/handler :ledger.plan/create
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [request-key (http/request-key request)
       written     (http/body request new-plan)
       whole       (entry/check (dissoc written :installments))
       parts       (plan/installments (:installments written) whole)
       _           (plans/create! database owner request-key parts)]
       http/recorded))))

(defmethod registry/handler :ledger.plan/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (plans/delete! database owner id))))))

(defmethod registry/handler :ledger.plan/settle
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (plans/settle! database
                                   owner
                                   id
                                   (common/today clock)))))))

(defmethod registry/handler :ledger.plan/anticipate
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [id                  (common/id-of request)
       {:keys [remaining]} (http/query
                            request
                            {:remaining (fields/optional fields/whole-text)})]
       (common/done (plans/anticipate! database
                                       owner
                                       id
                                       remaining
                                       (common/today clock)))))))

;; Recurring entries

(def ^:private new-recurring
  "A recurring entry, and the :source, which is the entry that the person
   decided to repeat."
  (fields/object (assoc recurring/fields
                        :source
                        (fields/optional check/link))))

(defmethod registry/handler :ledger.recurring/list
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (store/recurring database owner)))))

(defmethod registry/handler :ledger.recurring/summary
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (recurring/summarize (store/recurring database owner))))))

(defmethod registry/handler :ledger.recurring/create
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [written (http/body request new-recurring)
                      one     (recurring/check (common/today clock)
                                               (dissoc written :source))
                      created (store/create! database
                                             owner
                                             one
                                             (:source written))]
       (http/created created)))))

(defmethod registry/handler :ledger.recurring/update
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id      (common/id-of request)
                      written (http/body request recurring/draft)
                      one     (recurring/check (common/today clock) written)]
       (common/done (store/update! database owner id one))))))

(defmethod registry/handler :ledger.recurring/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (store/delete! database owner id))))))

(defmethod registry/handler :ledger.recurring/apply-all
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [month   (common/month-in-query request)
                      created (store/apply! database owner month nil)]
       (http/ok {:created created})))))

(defmethod registry/handler :ledger.recurring/apply-one
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id      (common/id-of request)
                      month   (common/month-in-query request)
                      created (store/apply! database owner month id)]
       (http/ok {:created created})))))
