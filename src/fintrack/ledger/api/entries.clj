(ns fintrack.ledger.api.entries
  "The entries of each month, and what a person does to one or to many of them."
  (:require
   [borba.handlers.registry :as registry]
   [borba.railway :as railway]
   [clojure.set :as set]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.change :as change]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.month :as month]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

(def ^:private batch-megabytes 32)

;; Reading

(def ^:private account-chosen
  "Reads the account of a filter. The word none asks for what is in no account."
  (fn [written]
    (if (= "none" written) :none (fields/identifier written))))

(def ^:private filter-fields
  "What selects entries. Each condition is optional, and all of them apply
   together."
  {:search    (fields/optional fields/text)
   :tag       (fields/optional fields/text)
   :account   (fields/optional account-chosen)
   :category  (fields/optional fields/category)
   :direction (fields/optional fields/direction)
   :from      (fields/optional fields/date)
   :to        (fields/optional fields/date)})

(defn- wanted-by
  "Returns the filter that the address has, as month/accepting takes it."
  [parameters]
  (-> parameters
      (dissoc :month)
      (set/rename-keys {:search :text})
      entry/present))

(def ^:private content (fields/object entry/fields))

(def ^:private batch
  (fields/object {:entries (fields/default (fields/many content) [])}))

(def ^:private many-ids (fields/default (fields/many fields/identifier) []))
(def ^:private selection (fields/object {:ids many-ids}))

(def ^:private category-choice
  (fields/object {:ids many-ids :category (fields/optional fields/category)}))

(def ^:private account-choice
  (fields/object {:ids many-ids :account (fields/optional check/link)}))

(defn- entry-in
  "Returns the entry that the body has, or the failure."
  [request]
  (result/attempt [written (http/body request content)]
    (entry/check written)))

(defn- check-batch
  "Accepts every entry, or none."
  [written]
  (if (<= 1 (count written) common/max-batch)
    (let [checked (mapv entry/check written)
          refused (filter railway/left? checked)]
      (if (empty? refused)
        checked
        (check/invalid (into []
                             (comp (mapcat (comp :fields railway/unwrap))
                                   (distinct))
                             refused))))
    (check/invalid ["entries"])))

(defn- selection-in
  "Returns the entries that the body selects, or the failure."
  [request]
  (result/attempt [{:keys [ids]} (http/body request selection)]
    (common/selected ids)))

;; Months

(defmethod registry/handler :ledger.month/list
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner]}]
     ;; Every one with entries, and always the current one and the next, to plan
     ;; it.
     (let [current (calendar/month-of (common/today clock))]
       (http/ok {:current current
                 :months  (->> (entries/months database owner)
                               (into #{current (calendar/add-months current 1)})
                               (sort #(compare %2 %1)))})))))

(defmethod registry/handler :ledger.month/changes
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [month (common/month-in-path request)]
       (http/ok (change/compare-months
                 (common/today clock)
                 month
                 (entries/of-month database owner month)
                 (entries/of-month database
                                   owner
                                   (calendar/add-months month -1))))))))

(defmethod registry/handler :ledger.entry/of-month
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [parameters (http/query request
                              (assoc filter-fields
                                     :month
                                     (fields/required fields/month)))]
       (let [{chosen :month} parameters]
         (http/ok (month/shown
                   (month/view chosen
                               (wanted-by parameters)
                               (entries/of-month database owner chosen)))))))))

(defmethod registry/handler :ledger.entry/search
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [parameters (http/query request filter-fields)]
       (http/ok (month/shown
                 (month/search (wanted-by parameters)
                               (entries/of-every-month database owner))))))))

;; One entry

(defmethod registry/handler :ledger.entry/create
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [request-key (http/request-key request)
                      one         (entry-in request)
                      recorded    (entries/create! database
                                                   owner
                                                   request-key
                                                   one)]
       (http/created (entry/shown recorded))))))

(defmethod registry/handler :ledger.entry/update
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id  (common/id-of request)
                      one (entry-in request)]
       (common/done (entries/update! database owner id one))))))

(defmethod registry/handler :ledger.entry/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (entries/delete! database owner [id]))))))

(defmethod registry/handler :ledger.entry/take-back
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (entries/take-back! database owner [id]))))))

(defmethod registry/handler :ledger.entry/clear
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (common/done (entries/clear! database owner)))))

;; Many entries

(defmethod registry/handler-body :ledger.entry/create-many
  [_]
  {:kind           :json
   :max-body-bytes (common/megabytes batch-megabytes)})

(defmethod registry/handler :ledger.entry/create-many
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [request-key (http/request-key request)
                      written     (http/body request batch)
                      checked     (check-batch (:entries written))]
       (common/done (entries/create-batch! database
                                           owner
                                           request-key
                                           checked))))))

(defmethod registry/handler :ledger.entry/set-category
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [{:keys [ids category]} (http/body request category-choice)
                      chosen                 (common/selected ids)]
       (if category
         (common/done (entries/set-category! database owner chosen category))
         (check/invalid ["category"]))))))

(defmethod registry/handler :ledger.entry/set-account
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [{:keys [ids account]} (http/body request account-choice)
                      chosen                (common/selected ids)]
       (common/done (entries/set-account! database owner chosen account))))))

(defmethod registry/handler :ledger.entry/delete-many
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [chosen (selection-in request)]
       (common/done (entries/delete! database owner chosen))))))

(defmethod registry/handler :ledger.entry/take-back-many
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [chosen (selection-in request)]
       (common/done (entries/take-back! database owner chosen))))))
