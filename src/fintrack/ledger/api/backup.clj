(ns fintrack.ledger.api.backup
  "Everything that the ledger keeps about an owner, to take away and to bring
   back."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.backup :as backup]
   [fintrack.ledger.store.backup :as store]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

(def ^:private truth-text
  "Reads true or false from an address."
  (fields/reading {"true" true "false" false}))

(defmethod registry/handler :ledger.backup/take
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (backup/shown (store/backup database owner))))))

(defmethod registry/handler-body :ledger.backup/restore
  [_]
  {:kind :json :max-body-bytes (common/megabytes 64)})

(defmethod registry/handler :ledger.backup/restore
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [{:keys [dry-run]} (http/query request
                                     {:dry-run (fields/default truth-text
                                                               false)})
       written           (http/body request backup/draft)
       content           (backup/check (common/today clock) written)]
       (common/done (if dry-run
                      (store/try-restore database owner content)
                      (store/restore! database owner content)))))))
