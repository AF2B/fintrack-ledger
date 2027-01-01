(ns fintrack.ledger.service.attachments-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is use-fixtures]]
   [fintrack.ledger.service.world :as world]
   [fintrack.service.testing :as testing])
  (:import
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(use-fixtures :once world/with-service)

(def ^:private largest-receipt (* 2 1024 1024))

(def ^:private receipts-limit
  "How many of the largest ones a person may keep."
  10)

(def ^:private picture
  (.getBytes "\u0089PNG\r\n\u001a\n synthetic" "ISO-8859-1"))

(defn- entry-path
  [id]
  (str "/transactions/" id))

(defn- receipt-path
  [id]
  (str (entry-path id) "/receipt"))

(defn- coupon-path
  [id]
  (str (entry-path id) "/coupon"))

(defn- attach
  [person id content]
  (world/status person :put (receipt-path id) content))

(defn- proved
  "Returns which entries of this month have a receipt."
  [person]
  (map (comp true? :has_receipt)
       (:transactions (world/month person "2026-04"))))

(deftest ^:integration a-receipt-follows-its-entry
  (let [me       (world/somebody)
        stranger (world/somebody)
        id       (world/purchase me)
        receipt  (receipt-path id)]
    (is (= 404 (world/status me :get receipt)))
    (is (= [false] (proved me)))
    (is (= 204 (attach me id "%PDF-1.7")))
    (is (= 204 (attach me id picture)))
    (is (Arrays/equals ^bytes picture (world/file-at me receipt)))
    (is (= [true] (proved me)))
    (is (= 404 (world/status stranger :get receipt)))
    (is (= 404 (attach stranger id picture)))
    (is (= 204 (world/status me :delete (entry-path id))))
    (is (= 204 (world/status me :post (str (entry-path id) "/restore"))))
    (is (= [true] (proved me)) "it comes back with its receipt")
    (is (= 204 (world/close me "2026-04")))
    (is (= 409 (attach me id picture)))
    (is (= 409 (world/status me :delete receipt)))
    (is (= 200 (world/status me :get receipt)))
    (is (= 204 (world/reopen me "2026-04")))
    (is (= 204 (world/status me :delete receipt)))
    (is (= 204 (world/status me :delete receipt)))
    (is (= 404 (world/status me :get receipt)))
    (is (= 204 (attach me id picture)))
    (is (= 204 (world/status me :delete "/transactions")))
    (is (= 404 (world/status me :get receipt)))))

(deftest ^:integration receipts-that-are-refused
  (let [me      (world/somebody)
        id      (world/purchase me)
        largest (Arrays/copyOf ^bytes picture (int largest-receipt))]
    (is (= 422 (attach me id "<html>")))
    (is (= 422 (attach me id "")))
    (is (= 413 (attach me id (byte-array (inc largest-receipt)))))
    (dotimes [_ (dec receipts-limit)]
      (is (= 204 (attach me (world/purchase me) largest))))
    (let [final (world/purchase me)]
      (is (= 204 (attach me final largest)))
      (is (= 204 (attach me final largest))
          "it takes the place of the same file"))
    (is (= 409 (attach me (world/purchase me) picture)))
    ;; Somebody who has no more room still has a backup that works.
    (let [backup (world/file-at me "/backup")
          other  (world/somebody)]
      (is (= 204 (world/status other :put "/backup" backup)))
      (is (Arrays/equals backup (world/file-at other "/backup"))))))

(deftest ^:integration a-backup-leaves-out-the-receipt-of-a-removed-entry
  (let [me (world/somebody)
        id (world/purchase me)]
    (is (= 204 (attach me id picture)))
    (is (= 204 (world/status me :delete (entry-path id))))
    (is (= 204 (world/status (world/somebody)
                             :put
                             "/backup"
                             (world/file-at me "/backup"))))))

(deftest ^:integration a-backup-refuses-loose-receipts
  (let [me      (world/somebody)
        _       (attach me (world/purchase me) picture)
        backup  (world/fetch me "/backup")
        receipt (first (:receipts backup))]
    (doseq [receipts [[receipt receipt]
                      [(assoc receipt :transaction_id world/unknown-id)]
                      [(assoc receipt :content "AAAA")]]]
      (let [[status fields] (world/refused-fields
                             me
                             :put
                             "/backup"
                             (assoc backup :receipts receipts))]
        (is (= 422 status))
        (is (some #(str/starts-with? % "receipts[") fields))))
    (is (= [true] (proved me)))))

(defn- coffee
  "Returns a coupon with a single item, of the amount of a purchase. Its key
   repeats one digit."
  [digit day price]
  {:access_key  (str/join (repeat 44 digit))
   :store       "Mercado Azul"
   :date        day
   :total_cents 100
   :items       [{:description      "Café 500g"
                  :code             "1"
                  :quantity_e4      10000
                  :unit             "UN"
                  :unit_price_cents price
                  :total_cents      price}]})

(deftest ^:integration a-coupon-follows-its-entry
  (let [me       (world/somebody)
        stranger (world/somebody)
        id       (world/purchase me)
        path     (entry-path id)
        coupon   (coupon-path id)
        other    (coupon-path (world/purchase me))
        content  (coffee "1" world/today 100)]
    (is (= 404 (world/status me :get coupon)))
    (is (= 204 (world/status me :put coupon content)))
    (is (= 204 (world/status me :put coupon content)))
    (is (= content (world/fetch me coupon)))
    (is (= 404 (world/status stranger :get coupon)))
    (is (= 404 (world/status stranger :put coupon content)))
    (is (= 409 (world/status me :put other content)))
    (is (= 204 (world/status me :delete path)))
    (is (= 404 (world/status me :get coupon)))
    (is (= 204 (world/status me :post (str path "/restore"))))
    (is (= 200 (world/status me :get coupon)))
    (is (= 204 (world/status me :delete path)))
    (is (= 204 (world/status me :put other content)))
    (is (= 204 (world/close me "2026-04")))
    (is (= 409 (world/status me :put other content)))
    (is (= 409 (world/status me :delete other)))
    (is (= 204 (world/reopen me "2026-04")))
    (is (= 204 (world/status me :delete other)))
    (is (= 404 (world/status me :get other)))))

(deftest ^:integration coupons-that-are-refused
  (let [me      (world/somebody)
        coupon  (coupon-path (world/purchase me))
        matches "/transactions/coupon-matches?total_cents="]
    (is (= 422 (world/status me
                             :put
                             coupon
                             (assoc (coffee "1" world/today 100) :items []))))
    (is (= 400 (world/status me :get (str matches "x&date=x"))))
    (is (= 400 (world/status me
                             :get
                             (str matches "1&date=2026-04-15&key=%00"))))))

(deftest ^:integration a-coupon-finds-its-entry
  (let [me      (world/somebody)
        id      (world/purchase me)
        matches #(world/fetch me
                              (str "/transactions/coupon-matches"
                                   "?total_cents=100&date=" %2
                                   "&key=" (str/join (repeat 44 %1))))]
    ;; Income is never a purchase.
    (world/record me (world/entry "Salário" "outro" "entrada" 100 world/today))
    (let [found (matches "1" "2026-04-13")]
      (is (nil? (:recorded found)))
      (is (= [id] (map :id (:similar found)))))
    (is (= [] (:similar (matches "1" "2026-05-13"))))
    (is (= 204 (world/status me
                             :put
                             (coupon-path id)
                             (coffee "1" world/today 100))))
    (is (= id (get-in (matches "1" world/today) [:recorded :id])))
    (is (= [] (:similar (matches "2" world/today)))
        "it already has a coupon")))

(defn- keep-coupon
  "Records a purchase with a coupon, and returns its identifier."
  [person coupon]
  (let [id (world/purchase person)]
    (is (= 204 (world/status person :put (coupon-path id) coupon)))
    id))

(deftest ^:integration prices-and-the-backup-of-the-coupons
  (let [me        (world/somebody)
        inflation "/transactions/inflation"
        shopping  "/transactions/shopping"
        index     #(hash-map :index [{:month "2026-04" :change_bp %}])
        wanted    #(hash-map :description % :unit "UN" :quantity_e4 20000)
        ask       #(testing/data (testing/ask me :post %1 %2))]
    (keep-coupon me (coffee "1" "2026-03-01" 2000))
    (keep-coupon me (coffee "2" world/today 2600))
    (keep-coupon me (coffee "3" "2024-03-01" 1))
    (world/status me
                  :delete
                  (entry-path (keep-coupon me (coffee "4" "2026-02-01" 1))))
    (is (= {:count 1 :before_cents 2000 :now_cents 2600 :change_bp 3000}
           (:basket (world/fetch me "/transactions/prices"))))
    (let [few (ask inflation (index 50))]
      (is (= 1 (:count few)))
      (is (nil? (:basket few))))
    (is (= [422 "invalid_value"]
           (world/refusal me :post inflation (index 99999))))
    (let [found (ask shopping
                     {:items           [(wanted "cafe 500G") (wanted "Chá")]
                      :trip_cost_cents 500})]
      (is (= 5700 (get-in found [:plans 0 :total_cents])))
      (is (= world/today (get-in found [:plans 0 :lines 0 :price :date])))
      (is (= "Chá" (get-in found [:unknown 0 :description]))))
    (is (= [422 "invalid_value"]
           (world/refusal me :post shopping {:items [] :trip_cost_cents 500})))
    (let [backup (world/file-at me "/backup")
          other  (world/somebody)]
      (is (= 204 (world/status other :put "/backup" backup)))
      (is (Arrays/equals backup (world/file-at other "/backup")))
      (is (= (world/fetch me "/transactions/prices")
             (world/fetch other "/transactions/prices"))))))
