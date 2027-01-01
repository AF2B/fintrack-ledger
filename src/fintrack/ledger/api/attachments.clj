(ns fintrack.ledger.api.attachments
  "What a person keeps with an entry, its receipt and its fiscal coupon, and
   what the coupons tell about prices."
  (:require
   [borba.handlers.registry :as registry]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.inflation :as inflation]
   [fintrack.ledger.price :as price]
   [fintrack.ledger.receipt :as receipt]
   [fintrack.ledger.shopping :as shopping]
   [fintrack.ledger.store.coupons :as coupons]
   [fintrack.ledger.store.receipts :as receipts]
   [fintrack.result :as result]
   [fintrack.service.fields :as fields]
   [fintrack.service.file :as file]
   [fintrack.service.http :as http]))

;; Receipts

(defmethod registry/handler :ledger.receipt/find
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [id         (common/id-of request)
       content    (common/found (receipts/content database owner id))
       media-type (receipt/check content)]
       (file/response {:file-name  "comprovante"
                       :media-type media-type
                       :purpose    :show
                       :content    content})))))

(defmethod registry/handler-body :ledger.receipt/save
  [_]
  {:kind :bytes :max-body-bytes receipt/max-bytes})

(defmethod registry/handler :ledger.receipt/save
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner body-bytes] :as request}]
     (result/attempt [id (common/id-of request)
                      _  (receipt/check body-bytes)]
       (common/done (receipts/save! database owner id body-bytes))))))

(defmethod registry/handler :ledger.receipt/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (receipts/delete! database owner id))))))

;; Coupons

(defmethod registry/handler :ledger.coupon/find
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id  (common/id-of request)
                      one (common/found (coupons/of-entry database owner id))]
       (http/ok one)))))

(defmethod registry/handler :ledger.coupon/save
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id      (common/id-of request)
                      written (http/body request coupon/draft)
                      one     (coupon/check written)]
       (common/done (coupons/save! database
                                   owner
                                   (assoc one :transaction-id id)))))))

(defmethod registry/handler :ledger.coupon/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (coupons/delete! database owner id))))))

(defmethod registry/handler :ledger.coupon/matches
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt
      [purchase (http/query request
                            {:key         (fields/required coupon/access-key)
                             :total-cents (fields/required fields/whole-text)
                             :date        (fields/required fields/date)})]
       (http/ok (-> (coupons/match database owner purchase)
                    (update :recorded #(some-> % entry/shown))
                    (update :similar #(mapv entry/shown %))
                    entry/present))))))

;; Prices

(defn- recent-coupons
  "Reads the purchases of the months whose prices are compared."
  [{:keys [database clock]} owner]
  (coupons/since database
                 owner
                 (calendar/add-months-to-date (common/today clock)
                                              (- price/compared-months))))

(defmethod registry/handler :ledger.price/compare
  [_ components]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (price/compare-prices (recent-coupons components owner))))))

(defmethod registry/handler :ledger.price/inflation
  [_ components]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [written (http/body request inflation/draft)
                      index   (inflation/check written)]
       (http/ok (inflation/measure index (recent-coupons components owner)))))))

(defmethod registry/handler :ledger.price/shopping
  [_ components]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [written (http/body request shopping/draft)
                      wanted  (shopping/check written)]
       (http/ok (shopping/plan wanted (recent-coupons components owner)))))))
