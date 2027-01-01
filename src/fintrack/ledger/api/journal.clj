(ns fintrack.ledger.api.journal
  "What a person did, and how a month was."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.journal :as journal]
   [fintrack.ledger.store.journal :as store]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http])
  (:import
   (java.time Clock Instant LocalDate)))

(set! *warn-on-reflection* true)

(def ^:private page-size 30)

(defn- day-of
  "Returns the day of an instant, where the owners live."
  [^Clock clock ^Instant instant]
  (LocalDate/ofInstant instant (.getZone clock)))

(defn- end-of
  "Returns the instant when a day ends, where the owners live."
  [^Clock clock ^LocalDate day]
  (.toInstant (.atStartOfDay (.plusDays day 1) (.getZone clock))))

(defmethod registry/handler :ledger.journal/list
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [{:keys [before]} (http/query
                         request
                         {:before (fields/optional fields/whole-text)})]
       (http/ok (journal/page-of
                 page-size
                 (day-of clock (store/known-since database owner))
                 (store/actions database owner before (inc page-size))))))))

(defmethod registry/handler :ledger.journal/month
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (let [known-since (day-of clock (store/known-since database owner))]
       (result/attempt
        [{:keys [month on until]}
         (http/query request
                     {:month (fields/required fields/month)
                      :on    (fields/required fields/date)
                      :until (fields/optional fields/date)})

         _ (when (calendar/before? on known-since)
             (check/invalid ["on"]))
         _ (when (and until (calendar/before? until on))
             (check/invalid ["until"]))]
         (let [told (store/instants database
                                    owner
                                    month
                                    (end-of clock on)
                                    (some->> until (end-of clock)))]
           (http/ok (journal/compare-instants known-since
                                              month
                                              (:current told)
                                              (:past-first told)
                                              (:past-second told)))))))))

(defmethod registry/handler :ledger.journal/undo
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (store/undo! database owner id))))))
