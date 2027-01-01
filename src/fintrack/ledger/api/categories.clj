(ns fintrack.ledger.api.categories
  "The categories, and which one an entry probably has."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.category :as category]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.category :as own-category]
   [fintrack.ledger.store.categories :as categories]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.ledger.suggestion :as suggestion]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.http :as http]))

(defmethod registry/handler :ledger.category/list
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (common/every-category database owner)))))

(defmethod registry/handler :ledger.category/create
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [written (http/body request own-category/draft)
                      label   (own-category/check-new written)
                      created (categories/create! database owner label)]
       (http/created created)))))

(defmethod registry/handler :ledger.category/remove
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [code (http/path request :id fields/category)
       ;; Nobody can remove a built-in category, so for this route it does not
       ;; exist.
       id   (common/found (category/custom-id code))]
       (common/done (categories/remove! database owner id))))))

(defn- guess
  "Returns the category that an entry probably has, with its direction. An
   expense comes first, since it is what people record the most. Without a
   guess, both are nil."
  [suggestions description]
  (or (first (for [direction [:expense :income]
                   :let      [found (suggestion/suggest suggestions
                                                        direction
                                                        description)]
                   :when     (not= category/other found)]
               {:category found :direction direction}))
      {:category nil :direction nil}))

(defmethod registry/handler :ledger.category/suggestion
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [{:keys [description]} (http/query
                              request
                              {:description (fields/default fields/text "")})]
       (http/ok (guess (suggestion/learn
                        (entries/category-uses database owner)
                        (common/every-category database owner))
                       description))))))
