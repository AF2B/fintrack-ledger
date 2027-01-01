(ns fintrack.ledger.shopping-test
  (:require
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.shopping :as shopping]
   [fintrack.money :as money]))

(defn- wanted
  [[description units]]
  {:description description
   :unit        "UN"
   :quantity-e4 (* units coupon/quantity-scale)})

(defn- list-of
  [trip items]
  {:items (mapv wanted items) :trip-cost-cents trip})

(defn- plans-of
  "Returns the plans of a list that must be valid."
  [trip
   items
   coupons]
  (shopping/plan (shopping/check (list-of trip items)) coupons))

(deftest two-stores-are-worth-it-only-when-they-pay-for-the-trip
  (let [coupons   [(sample/purchase 1
                                    sample/market
                                    "2026-03-01"
                                    [(sample/item "Café" 1 2000)
                                     (sample/item "Arroz" 1 3000)])
                   (sample/purchase 2
                                    sample/corner
                                    "2026-03-10"
                                    [(sample/item "Café" 1 2600)
                                     (sample/item "Arroz" 1 2500)])]
        stores-at #(->> (plans-of % [["Café" 1] ["Arroz" 1]] coupons)
                        :plans
                        (map :stores))]
    (is (= [[sample/market sample/corner] [sample/market]] (stores-at 499)))
    ;; Both cost the same: one trip is better.
    (is (= [[sample/market]] (stores-at 500)))))

(deftest the-latest-price-of-each-store-counts
  (let [coupons [(sample/purchase 1
                                  sample/market
                                  "2026-01-10"
                                  [(sample/item "Café" 1 1000)])
                 (sample/purchase 2
                                  sample/market
                                  "2026-03-10"
                                  [(sample/item "CAFÉ" 1 2000)])
                 (sample/purchase 3
                                  sample/corner
                                  "2026-02-10"
                                  [(sample/item "café" 1 1500)])]]
    (is (= [[{:amount-cents 1500
              :store        sample/corner
              :date         (sample/date "2026-02-10")}
             3000]]
           (->> (plans-of 0 [["cafe" 2]] coupons)
                :plans
                (mapcat :lines)
                (map (juxt :price :cost-cents)))))))

(deftest leaving-fewer-items-out-is-worth-more-than-the-price
  (let [found (plans-of 5000
                        [["Café" 1] ["Arroz" 1] ["Chá" 1]]
                        [(sample/purchase 1
                                          sample/market
                                          "2026-03-01"
                                          [(sample/item "Café" 1 100)])
                         (sample/purchase 2
                                          sample/corner
                                          "2026-03-10"
                                          [(sample/item "Café" 1 900)
                                           (sample/item "Arroz" 1 900)])])]
    (is (= [[sample/corner]] (map :stores (:plans found))))
    (is (= ["Chá"] (map :description (:unknown found))))))

(deftest a-list-that-is-not-valid
  (is (= ["items" "trip_cost_cents"]
         (sample/fields-of (shopping/check (list-of -1 [])))))
  (is (= ["items[1]" "items[2]"]
         (sample/fields-of
          (shopping/check (list-of 0 [["Café" 1] ["Café" 0] [" " 1]]))))))

;; Any list, and any purchases

(def ^:private products ["Arroz" "Café" "Feijão" "Leite"])
(def ^:private stores (map #(str "Mercado " %) "ABCDE"))

(def ^:private items
  (gen/vector (gen/tuple (gen/elements (cons "Chá" products))
                         (gen/choose 1 9))
              1
              6))

(def ^:private trips (gen/choose 0 2000))

(def ^:private purchases
  (gen/fmap #(map-indexed (fn [number [store product price]]
                            (sample/purchase number
                                             store
                                             "2026-03-10"
                                             [(sample/item product 1 price)]))
                          %)
            (gen/vector (gen/tuple (gen/elements stores)
                                   (gen/elements products)
                                   (gen/choose 1 5000))
                        0
                        12)))

(defn- in-order
  [found]
  (sort (map (juxt :description :quantity-e4) found)))

(check/defspec every-item-is-bought-missing-or-unknown sample/tries
  (prop/for-all
   [trip trips
    asked items
    coupons purchases]
    (let [{:keys [plans unknown]} (plans-of trip asked coupons)]
      (every? (fn [{:keys [lines missing total-cents] :as plan}]
                (and (= (in-order (map wanted asked))
                        (in-order (concat lines missing unknown)))
                     (= total-cents
                        (+ (money/total (map :cost-cents lines))
                           (* trip (count (:stores plan)))))))
              plans))))

(check/defspec no-store-alone-is-better sample/tries
  (prop/for-all
   [trip trips
    asked items
    coupons purchases
    store (gen/elements stores)]
    (let [alone   (plans-of trip asked (filter #(= store (:store %)) coupons))
          cost-of (fn [{[best] :plans unknown :unknown}]
                    [(+ (count unknown) (count (:missing best)))
                     (:total-cents best 0)])]
      (or (empty? (:plans alone))
          (not (pos? (compare (cost-of (plans-of trip asked coupons))
                              (cost-of alone))))))))
