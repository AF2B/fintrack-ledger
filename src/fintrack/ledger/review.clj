(ns fintrack.ledger.review
  "Compares the entries of files with what a person already has, before anything
   is recorded. Statements often overlap."
  (:require
   [fintrack.calendar :as calendar]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.coupon :as coupon]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.words :as words]
   [fintrack.text :as text]))

(def ^:private movement-of
  "Returns what two records of the same movement have in common: the bank and
   the person rarely describe it with the same words."
  (juxt :date :direction :amount-cents))

;; What a line of a file may repeat is kept by movement. Each known entry has
;; the :last-file that repeated it. A file repeats it only once: two coffees of
;; the same price are two entries.

(defn- remember
  [seen
   coupon?
   one]
  (update seen
          (movement-of one)
          (fnil conj [])
          {:description (:description one)
           :merchant    (words/merchant (:description one))
           :account     (:account one)
           :coupon?     coupon?
           :last-file   0}))

(defn- current-accounts
  "Returns which account a file means with the name of each one."
  [accounts]
  (let [named (account/by-name accounts)]
    (into {}
          (map (fn [{:keys [id] :as one}]
                 [id (get named (text/lower (:name one)) id)]))
          accounts)))

;; Each way to look for what an entry repeats returns pairs of a movement and
;; the function that tells whether one of its known entries fits.

(defn- same-account
  [one]
  #(entry/maybe-same-account? (:account %) (:account one)))

(defn- same-store
  [one]
  (let [merchant (words/merchant (:description one))]
    [[(movement-of one)
      (every-pred #(= merchant (:merchant %)) (same-account one))]]))

(defn- same-movement
  [one]
  [[(movement-of one) (same-account one)]])

(defn- same-purchase
  "A coupon has the day of the purchase, and a bank may record it later: the
   closest day comes first."
  [one]
  (for [distance (range 1 (inc coupon/match-days))
        days     [(- distance) distance]
        :let     [day (calendar/accepted (calendar/add-days (:date one) days))]
        :when    day]
    [(movement-of (assoc one :date day))
     (every-pred :coupon? (same-account one))]))

(defn- first-pair
  "Takes the first candidate that the file has not repeated yet. Returns its
   description and what is left, or nil."
  [file
   seen
   candidates]
  (some (fn [[movement fits?]]
          (let [known (get seen movement [])]
            (some (fn [place]
                    (let [found (known place)]
                      (when (and (not= file (:last-file found)) (fits? found))
                        [(:description found)
                         (assoc-in seen [movement place :last-file] file)])))
                  (range (count known)))))
        candidates))

(defn- mark-with
  "Marks the entries of a file that one way of looking finds."
  [file
   [known entries]
   candidates-of]
  (reduce (fn [[seen done] one]
            (let [[description left] (when-not (:repeats one)
                                       (first-pair file
                                                   seen
                                                   (candidates-of one)))]
              (if left
                [left (conj done (assoc one :repeats description))]
                [seen (conj done one)])))
          [known []]
          entries))

(defn- mark-repeated
  "Marks the entries of one file. The ones that also have the same description
   are paired first, so that each of the others is paired with what is left. The
   new entries are added to the ones that the next file may repeat.
   - seen: the entries that they may repeat
   - file: the number of the file, from 1
   - entries: the entries"
  [seen
   file
   entries]
  (let [[after marked] (reduce #(mark-with file %1 %2)
                               [seen entries]
                               [same-store same-movement same-purchase])]
    [(reduce #(remember %1 false %2) after (remove :repeats marked))
     marked]))

(defn review-files
  "Compares the entries of some files with what the person already has, and each
   file with the ones before it. Returns every entry, by day, with:
   - :closed?, which tells that its month is closed: it cannot be recorded;
   - :repeats, the description of an entry that the person already has, with the
     same day, direction and amount. The day of a purchase with a coupon may be
     a few days away.
   - files: the entries of each file
   - stored: every entry of the months that the files touch, and of the ones
     around
   - accounts: every account of the person, the removed ones included"
  [files
   stored
   accounts]
  (let [closed  (into #{}
                      (comp (filter :archived?) (map entry/month-of))
                      stored)
        current (current-accounts accounts)
        known   (reduce (fn [seen {:keys [account has-coupon?] :as one}]
                          (remember seen
                                    (boolean has-coupon?)
                                    (assoc one
                                           :account
                                           (get current account account))))
                        {}
                        stored)
        review  (fn [one]
                  (assoc one :closed? (contains? closed (entry/month-of one))))]
    (->> (map-indexed vector files)
         (reduce (fn [[seen done] [place entries]]
                   (let [[after marked] (mark-repeated seen
                                                       (inc place)
                                                       (map review entries))]
                     [after (into done marked)]))
                 [known []])
         second
         (sort-by :date)
         vec)))
