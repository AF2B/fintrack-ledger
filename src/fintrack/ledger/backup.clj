(ns fintrack.ledger.backup
  "Everything that the ledger keeps about an owner. Restoring a backup brings
   back exactly the state it was taken from.

   A backup has lists of :categories, :recurring entries, :accounts, :transfers,
   :archives, :transactions, :receipts and :coupons. An entry also has its
   links: the :archive-id, and the :recurring-id of the one that created it,
   with the :recurring-month that it was for. A receipt and a coupon have the
   :transaction-id of their entry. The content of a receipt is in base 64."
  (:require
   [borba.railway :as railway]
   [clojure.string :as str]
   [fintrack.category :as category]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.archive :as archive]
   [fintrack.ledger.category :as own-category]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.receipt :as receipt]
   [fintrack.ledger.recurring :as recurring]
   [fintrack.service.fields :as fields])
  (:import
   (java.util Base64)))

(set! *warn-on-reflection* true)

(def ^:private max-count
  "The most installments that the database keeps."
  Integer/MAX_VALUE)

;; Reading

(defn- decoded
  [written]
  (when (string? written)
    (try
      (.decode (Base64/getDecoder) ^String written)
      (catch IllegalArgumentException _ nil))))

(def ^:private named (fields/optional check/link))
(def ^:private no-text (fields/default fields/text ""))
(def ^:private no (fields/default fields/truth false))

(defn- listed
  [item]
  (fields/default (fields/many (fields/object item)) []))

(def draft
  "Reads a backup, before any check."
  (fields/object
   {:categories   (listed {:id       (fields/optional fields/category)
                           :label    no-text
                           :icon     no-text
                           :income   no
                           :removed? no})
    :recurring    (listed (assoc recurring/fields
                                 :id named
                                 :last-month (fields/optional fields/month)
                                 :applied-months (fields/default
                                                  (fields/many fields/month)
                                                  [])
                                 :first-month (fields/optional fields/month)))
    :accounts     (listed (assoc account/fields :id named :removed? no))
    :transfers    (listed (assoc account/transfer-fields :id named))
    :archives     (listed {:id            named
                           :name          no-text
                           :origin        (fields/optional
                                           (fields/reading archive/origins))
                           :month         (fields/optional fields/month)
                           :registered-on (fields/optional fields/date)})
    :transactions (listed (assoc entry/fields
                                 :id named
                                 :installment (fields/optional
                                               (fields/object
                                                {:plan-id (fields/required
                                                           fields/identifier)
                                                 :number  (fields/required
                                                           fields/integer)
                                                 :count   (fields/required
                                                           fields/integer)}))
                                 :has-receipt? no
                                 :has-coupon? no
                                 :archive-id (fields/optional fields/identifier)
                                 :recurring-id (fields/optional
                                                fields/identifier)
                                 :recurring-month (fields/optional
                                                   fields/month)))
    :receipts     (listed {:transaction-id named
                           :content        (fields/default
                                            (fields/reading decoded)
                                            (byte-array 0))})
    :coupons      (listed (assoc coupon/fields :transaction-id named))}))

;; Checking. Each item is checked alone: what is not valid becomes nil, and the
;; place of it in its list becomes a failure.

(defn- valid
  [result]
  (when-not (railway/left? result)
    result))

(defn- distinct-by
  "Turns an item whose key repeats into nil. An item without a key repeats
   nothing."
  [key-of items]
  (second
   (reduce (fn [[seen done] item]
             (let [item-key (some-> item key-of)]
               (if (contains? seen item-key)
                 [seen (conj done nil)]
                 [(cond-> seen item-key (conj item-key)) (conj done item)])))
           [#{} []]
           items)))

(defn- check-category
  [{:keys [id] :as written}]
  (when (some-> id category/custom-id)
    (some->> (valid (own-category/check written))
             (merge written))))

(defn- check-account
  [{:keys [id] :as written}]
  (when id
    (valid (account/check written))))

(defn- check-transfer
  [{:keys [accounts]} {:keys [id from to] :as written}]
  (when (and id (accounts from) (accounts to))
    (valid (account/check-transfer written))))

(defn- check-archive
  "Only a closed month has a month."
  [{:keys [id origin month registered-on] :as written}]
  (let [archive-name (:name written)]
    (when (and id
               origin
               registered-on
               (= (some? month) (= archive/closed origin))
               (not= "" archive-name)
               (not (str/includes? archive-name "\u0000")))
      written)))

(defn- placed?
  "Tells whether the category and the account of an item are there."
  [{:keys [categories accounts]} {:keys [category account]}]
  (and (contains? categories category)
       (or (nil? account) (contains? accounts account))))

(defn- check-recurring
  [any-day
   links
   {:keys [id last-month applied-months first-month] :as written}]
  (when id
    (when-let [checked (valid (recurring/check any-day written))]
      (when (placed? links checked)
        (-> checked
            (assoc :id id
                   :applied-months applied-months
                   :first-month first-month)
            entry/present
            (assoc :last-month last-month))))))

(defn- installment?
  [{:keys [number] :as place}]
  (<= 1 number (:count place) max-count))

(defn- where-its-month-is?
  "A closed month has no open entry."
  [{:keys [archives closed-months]}
   archive-id
   month]
  (if archive-id
    (when-let [found (archives archive-id)]
      (contains? #{nil month} (:month found)))
    (not (contains? closed-months month))))

(defn- check-transaction
  [links
   {:keys [id installment archive-id recurring-id recurring-month] :as written}]
  (when-let [checked (and id (valid (entry/check written)))]
    (when (and (= (some? recurring-id) (some? recurring-month))
               (placed? links checked)
               (or (nil? installment) (installment? installment))
               (where-its-month-is? links archive-id (entry/month-of checked)))
      (entry/present (merge written checked {:account (:account checked)})))))

(defn- check-receipts
  [{:keys [transactions]} items]
  (let [size-of  #(alength ^bytes (:content %))
        sizes    (rest (reductions + 0 (map size-of items)))
        receipt? (fn [{:keys [transaction-id content] :as one} size-until]
                   (and (<= size-until receipt/max-bytes-of-owner)
                        (<= (size-of one) receipt/max-bytes)
                        (contains? transactions transaction-id)
                        (receipt/media-type content)))]
    (distinct-by :transaction-id
                 (map #(when (receipt? %1 %2) %1) items sizes))))

(defn- check-coupons
  [{:keys [transactions]} items]
  (->> items
       (map (fn [{:keys [transaction-id] :as one}]
              (when (contains? transactions transaction-id)
                (valid (coupon/check one)))))
       (distinct-by :access-key)
       (distinct-by :transaction-id)))

(defn- without-failures
  "An invalid list already refuses the backup: what refers to it is not judged
   by what is missing from it."
  [items]
  (if (every? some? items) items []))

(defn check
  "Returns a backup whose every item is valid, and refers to others of the same
   backup, or the failure with the place of each invalid item, such as
   transactions[3].
   - any-day: any day: the rules of a recurring entry ask for one
   - written: what `draft` reads"
  [any-day written]
  (let [ids-of       #(into #{} (map :id) %)
        categories   (->> (map check-category (:categories written))
                          (distinct-by :id))
        accounts     (distinct-by :id (map check-account (:accounts written)))
        ;; A month is closed only once.
        archives     (->> (map check-archive (:archives written))
                          (distinct-by :month)
                          (distinct-by :id))
        known        (without-failures archives)
        links        {:categories    (into (ids-of category/builtins)
                                           (map :id)
                                           (without-failures categories))
                      :accounts      (ids-of (without-failures accounts))
                      :archives      (into {} (map (juxt :id identity)) known)
                      :closed-months (into #{} (keep :month) known)
                      :transactions  (disj (ids-of (:transactions written))
                                           nil)}
        transfers    (mapv #(check-transfer links %) (:transfers written))
        recurring    (mapv #(check-recurring any-day links %)
                           (:recurring written))
        transactions (mapv #(check-transaction links %)
                           (:transactions written))
        receipts     (check-receipts links (:receipts written))
        coupons      (check-coupons links (:coupons written))]
    (check/accept (mapcat (fn [[list-name items]]
                            (check/place-rules list-name some? items))
                          [["categories" categories]
                           ["accounts" accounts]
                           ["transfers" transfers]
                           ["archives" archives]
                           ["recurring" recurring]
                           ["transactions" transactions]
                           ["receipts" receipts]
                           ["coupons" coupons]])
                  {:categories   categories
                   :recurring    recurring
                   :accounts     accounts
                   :transfers    transfers
                   :archives     archives
                   :transactions transactions
                   :receipts     receipts
                   :coupons      coupons})))

(defn shown
  "Returns a backup as the service tells it.
   - backup: the backup"
  [backup]
  (-> backup
      (update :transactions #(mapv entry/shown %))
      (update :receipts
              (fn [receipts]
                (mapv #(update % :content
                               (fn [^bytes content]
                                 (.encodeToString (Base64/getEncoder) content)))
                      receipts)))))
