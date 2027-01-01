(ns fintrack.ledger.price-test
  (:require
   [clojure.string :as str]
   [clojure.test :refer [are deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.price :as price]
   [fintrack.ledger.receipt :as receipt]
   [fintrack.ledger.sample :as sample]))

(set! *warn-on-reflection* true)

(defn- at
  [store day amount]
  {:amount-cents amount :store store :date (sample/date day)})

(deftest prices-are-followed-from-store-to-store
  (let [{:keys [products basket]}
        (price/compare-prices
         [(sample/purchase 3
                           sample/market
                           "2026-04-10"
                           [(sample/item "CAFE  500G" 2 2600)
                            (sample/item "Arroz" 1 3000)])
          (sample/purchase 1
                           sample/market
                           "2026-01-10"
                           [(sample/item "Café 500g" 1 2000)
                            ;; What came for free has no price.
                            (sample/item "Sacola" 1 0)])
          (sample/purchase 2
                           sample/corner
                           "2026-02-10"
                           [(sample/item "café 500g" 1 2400)])])]
    (is (= 2 (count products)))
    (is (= {:description "Café 500g"
            :unit        "UN"
            :days        3
            :first       (at sample/market "2026-01-10" 2000)
            :latest      (at sample/market "2026-04-10" 2600)
            ;; The old price of the same store is gone.
            :cheapest    (at sample/corner "2026-02-10" 2400)
            :change-bp   3000}
           (first products)))
    (is (= {:count 1 :before-cents 4000 :now-cents 5200 :change-bp 3000}
           basket))))

(deftest the-quantities-of-the-last-day-add-up
  (let [{:keys [products basket]}
        (price/compare-prices
         [(sample/purchase 1
                           sample/market
                           "2026-01-10"
                           [(sample/item "Leite" 9 400)])
          (sample/purchase 2
                           sample/market
                           "2026-02-10"
                           [(sample/item "Leite" 1 500)
                            (sample/item "Leite" 2 500)])])]
    (is (= [2] (map :days products)))
    (is (= [1 1200 1500]
           ((juxt :count :before-cents :now-cents) basket)))))

(deftest a-comparison-needs-two-days
  (let [{:keys [products basket]}
        (price/compare-prices
         [(sample/purchase 1
                           sample/market
                           "2026-01-10"
                           [(sample/item "Leite" 1 400)
                            (sample/item "Leite" 1 500)])])]
    (is (= 1 (count products)))
    (is (= {:count 0 :before-cents 0 :now-cents 0 :change-bp 0} basket))))

(check/defspec the-order-of-the-coupons-changes-nothing sample/tries
  (prop/for-all
   [[shuffled coupons]
    (gen/let [price (gen/choose 1 100000000)
              units (gen/choose 1 1000)
              coupons (gen/return
                       (for [[number store day names]
                             [[1 sample/market "2026-01-10" ["Arroz" "Leite"]]
                              [2 sample/corner "2026-02-10" ["Arroz"]]
                              [3 sample/market "2026-03-10" ["Arroz" "Leite"]]]]
                         (sample/purchase number
                                          store
                                          day
                                          (map #(sample/item % units price)
                                               names))))
              shuffled (gen/shuffle coupons)]
      [shuffled coupons])]
    (let [{:keys [basket] :as prices} (price/compare-prices coupons)]
      (and (= (:before-cents basket) (:now-cents basket))
           (= prices (price/compare-prices shuffled))))))

(deftest a-coupon-that-is-not-valid
  (let [valid (assoc (sample/purchase 1
                                      sample/market
                                      "2026-04-10"
                                      [(sample/item "Café" 1 2600)])
                     :total-cents 2600)]
    (is (= valid (coupon/check valid)))
    (are [field change] (= [field]
                           (sample/fields-of
                            (coupon/check (merge valid change))))
      "access_key"  {:access-key "123"}
      "store"       {:store " "}
      "date"        {:date nil}
      "total_cents" {:total-cents 0}
      "items"       {:items []}
      "items[0]"    {:items [(sample/item "Café" 0 2600)]})))

(defn- bytes-of
  "Returns the bytes of a text whose letters are all below 256."
  [^String written]
  (.getBytes written "ISO-8859-1"))

(deftest a-receipt-is-a-picture-or-a-pdf
  (testing "what starts with the mark of its format"
    (are [media content] (= media (receipt/check (bytes-of content)))
      "image/jpeg"      "\u00ff\u00d8\u00ff\u00e0 picture"
      "image/png"       "\u0089PNG\r\n\u001a\n picture"
      "image/webp"      "RIFF\u0010\u0000\u0000\u0000WEBPVP8 "
      "application/pdf" "%PDF-1.7 page"))

  (testing "anything else"
    (doseq [content [""
                     "text"
                     "<html><script>alert(1)</script>"
                     "<svg onload='x'/>"
                     "GIF89a"
                     "RIFF"
                     "RIFF\u0010\u0000\u0000\u0000WAVE"
                     " %PDF-1.7"]]
      (is (= ["receipt"]
             (sample/fields-of (receipt/check (bytes-of content))))
          (str/trim content)))))
