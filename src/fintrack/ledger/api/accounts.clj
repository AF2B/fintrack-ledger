(ns fintrack.ledger.api.accounts
  "Accounts, credit cards and the money that moves between them."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.card :as card]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.store.accounts :as accounts]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

(def ^:private listed-transfers 100)

(defn- account-in
  "Returns the account that the body has, or the failure."
  [request]
  (result/attempt [written (http/body request account/draft)]
    (account/check written)))

(defn- transfer-in
  "Returns the transfer that the body has, or the failure."
  [request]
  (result/attempt [written (http/body request account/transfer-draft)]
    (account/check-transfer written)))

(defn- find-account
  "Returns an account with its position, or the failure."
  [database
   owner
   day
   id]
  (common/found (first (filter #(= id (:id %))
                               (accounts/accounts database owner day)))))

;; Accounts

(defmethod registry/handler :ledger.account/list
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (mapv account/shown
                    (accounts/accounts database
                                       owner
                                       (common/today clock)))))))

(defmethod registry/handler :ledger.account/create
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [written (account-in request)
                      created (accounts/create! database owner written)]
       (http/created (account/shown created))))))

(defmethod registry/handler :ledger.account/update
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id      (common/id-of request)
                      written (account-in request)]
       (common/done (accounts/update! database owner id written))))))

(defmethod registry/handler :ledger.account/remove
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (accounts/remove! database owner id))))))

;; Statements

(defmethod registry/handler :ledger.account/statements
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (let [today (common/today clock)]
       (result/attempt [id  (common/id-of request)
                        one (find-account database owner today id)]
         (http/ok
          (if-let [chosen (:card one)]
            (card/statements chosen
                             today
                             one
                             (map card/charge-of
                                  (entries/of-accounts
                                   database
                                   owner
                                   [id]
                                   (card/window chosen today))))
            [])))))))

(defn- months-of-statement
  "A statement has the entries of the month when it closes and of the one
   before."
  [closes-on]
  (let [month (calendar/month-of closes-on)]
    [(calendar/add-months month -1) month]))

(defmethod registry/handler :ledger.account/statement
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [id        (common/id-of request)
       closes-on (http/path request :closing fields/date)
       one       (find-account database owner (common/today clock) id)
       chosen    (common/found (:card one))
       inside    (card/statement-entries
                  chosen
                  closes-on
                  (entries/of-accounts database
                                       owner
                                       [id]
                                       (months-of-statement closes-on)))]
       (http/ok (month/shown inside))))))

;; Transfers

(defmethod registry/handler :ledger.transfer/list
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (accounts/latest-transfers database owner listed-transfers)))))

(defmethod registry/handler :ledger.transfer/create
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [request-key (http/request-key request)
                      written     (transfer-in request)]
       (common/done (accounts/create-transfer! database
                                               owner
                                               request-key
                                               written))))))

(defmethod registry/handler :ledger.transfer/update
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id      (common/id-of request)
                      written (transfer-in request)]
       (common/done (accounts/update-transfer! database owner id written))))))

(defmethod registry/handler :ledger.transfer/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (accounts/delete-transfer! database owner id))))))
