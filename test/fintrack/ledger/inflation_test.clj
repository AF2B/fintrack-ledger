(ns fintrack.ledger.inflation-test
  (:require
   [clojure.test :refer [deftest is]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.inflation :as inflation]
   [fintrack.ledger.sample :as sample]
   [fintrack.money :as money]))

(def ^:private products ["Arroz" "Café" "Feijão" "Leite" "Pão"])

(defn- purchases
  "Each product costs R$ 1,00 in January, and these prices in March."
  [latest]
  (mapcat (fn [number product price]
            [(sample/purchase (* 2 number)
                              sample/market
                              "2026-01-10"
                              [(sample/item product 1 100)])
             (sample/purchase (inc (* 2 number))
                              sample/corner
                              "2026-03-10"
                              [(sample/item product 1 price)])])
          (range)
          products
          latest))

(def ^:private same-prices (purchases (repeat 100)))

(defn- index-of
  [known]
  (inflation/check {:index (for [[month change] known]
                             {:month     (sample/month month)
                              :change-bp change})}))

(defn- official-of
  [known]
  (let [{:keys [official]} (:basket (inflation/measure (index-of known)
                                                       same-prices))]
    (when official
      [(:amount-cents official) (str (:until official))])))

(deftest the-basket-beside-the-official-index
  (let [found (inflation/measure (index-of {"2026-01" 5000
                                            "2026-02" 1000
                                            "2026-03" 1000
                                            "2026-04" 5000})
                                 (purchases [150 110 90 200 100]))]
    (is (= [500 650] ((juxt :before-cents :now-cents) (:basket found))))
    ;; Only February and March are between the two purchases: 1.1 times 1.1.
    (is (= 605 (get-in found [:basket :official :amount-cents])))
    (is (= ["Leite" "Arroz" "Café" "Pão" "Feijão"]
           (map :description (:products found))))))

(deftest few-products-tell-nothing
  (let [found (inflation/measure {} (take 8 same-prices))]
    (is (= [4 nil []] ((juxt :count :basket :products) found)))))

(deftest purchases-that-are-close-do-not-count
  (let [close (map-indexed (fn [number day]
                             (sample/purchase number
                                              sample/market
                                              day
                                              (map #(sample/item % 1 100)
                                                   products)))
                           ["2026-01-10" "2026-02-06"])]
    (is (zero? (:count (inflation/measure {} close))))))

(deftest what-the-official-index-covers
  (is (nil? (official-of {"2026-03" 100}))
      "it does not reach the first purchase")
  (is (= [505 "2026-02"] (official-of {"2026-02" 100}))
      "the last months may not be out yet"))

(deftest an-index-that-is-not-one
  (let [january {:month (sample/month "2026-01") :change-bp 1}]
    (is (= ["index"]
           (sample/fields-of
            (inflation/check {:index [(assoc january :change-bp 10001)]}))
           (sample/fields-of
            (inflation/check {:index (repeat 61 january)}))))))

(def ^:private prices
  (gen/vector (gen/choose 1 100000000) (count products)))

(check/defspec what-each-product-weighs-adds-up sample/tries
  (prop/for-all [coupons (gen/bind (gen/fmap (comp vec purchases) prices)
                                   gen/shuffle)]
    (let [{:keys [basket] :as found} (inflation/measure {} coupons)

          weights (map :increase-cents (:products found))]
      (and (= (- (:now-cents basket) (:before-cents basket))
              (money/total weights))
           (= weights (sort > weights))))))

(check/defspec an-index-that-does-not-move-leaves-the-cost sample/tries
  (prop/for-all [latest prices]
    (let [index  (index-of {"2026-02" 0 "2026-03" 0})
          basket (:basket (inflation/measure index
                                             (purchases latest)))]
      (= (:before-cents basket)
         (get-in basket [:official :amount-cents])))))
