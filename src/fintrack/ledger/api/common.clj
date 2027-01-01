(ns fintrack.ledger.api.common
  "What every group of routes needs to answer."
  (:require
   [borba.railway :as railway]
   [fintrack.ledger.category :as category]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.store.categories :as categories]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]
   [fintrack.service.problem :as problem])
  (:import
   (java.time Clock LocalDate)))

(set! *warn-on-reflection* true)

(def max-batch
  "The most entries to review and to record at once. It is years of statements,
   and still a list that a person can review. More than that belongs to the
   history."
  5000)

(def ^:private max-selected
  "Far above the entries of a month, which is what a person selects."
  5000)

(def ^:private megabyte (* 1024 1024))

(defn megabytes
  "Returns how many bytes some megabytes have.
   - size: how many megabytes"
  [size]
  (* size megabyte))

(defn today
  "Returns the day where the owners live.
   - clock: the clock of the service"
  [^Clock clock]
  (LocalDate/now clock))

;; Answering

(def ^:private conflict-status 409)

(defn- conflict
  [code title]
  (problem/refuse (problem/problem conflict-status code title)))

(defn- explain
  "Returns the failure that tells the caller why a rule of the ledger refused a
   change."
  [{:keys [error] :as reason}]
  (case error
    :not-found       (problem/refuse problem/not-found)
    :invalid         (problem/invalid-fields (:fields reason))
    :invalid-lines   (problem/invalid-lines (:lines reason))
    :duplicate       (conflict "duplicate" "The resource already exists")
    :already-sent    (conflict "already_sent"
                               (str "The same request was recorded with other"
                                    " values"))
    :changed-since   (conflict "changed_since"
                               "A later change touched the same entries")
    :plan-changed    (conflict "plan_changed"
                               "The plan changed since it was read")
    :nothing-ahead   (conflict "nothing_ahead"
                               "The plan has no installment ahead")
    :month-closed    (conflict "month_closed" "The month is closed")
    :month-empty     (conflict "month_empty" "The month has no entries")
    :receipts-full   (conflict "receipts_full"
                               "There is no room for another receipt")))

(defn owned
  "Returns a handler for somebody, as `http/owned`, whose action may also return
   a failure of the rules of the ledger.
   - action: a function of the request that returns a response or a failure"
  [action]
  (http/owned
   (fn [request]
     (let [answer (action request)
           reason (when (railway/left? answer) (railway/unwrap answer))]
       (if (:error reason)
         (explain reason)
         answer)))))

(defn done
  "Returns the answer of a change that has nothing to tell, or its failure.
   - change: what the change returned"
  [change]
  (result/attempt [_ change]
    http/done))

(defn found
  "Returns something that must be there, or the failure.
   - item: what was found, or nil"
  [item]
  (if (nil? item)
    (railway/failure :not-found)
    item))

;; Reading

(defn id-of
  "Returns the identifier that the path has, or the failure.
   - request: the request"
  [request]
  (http/path request :id fields/identifier))

(defn month-in-path
  "Returns the month that the path has, or the failure.
   - request: the request"
  [request]
  (http/path request :month fields/month))

(defn month-in-query
  "Returns the month that the address must tell, or the failure.
   - request: the request"
  [request]
  (result/attempt [{:keys [month]} (http/query
                                    request
                                    {:month (fields/required fields/month)})]
    month))

(defn selected
  "Returns each selected entry once, or the failure of a selection that is empty
   or too long.
   - ids: the identifiers of the entries"
  [ids]
  (if (<= 1 (count ids) max-selected)
    (into [] (distinct) ids)
    (check/invalid ["ids"])))

(defn every-category
  "Returns the built-in categories and the ones that the owner created.
   - database: the database
   - owner: who they belong to"
  [database owner]
  (category/all (categories/categories database owner)))
