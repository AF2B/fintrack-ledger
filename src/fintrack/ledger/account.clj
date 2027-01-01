(ns fintrack.ledger.account
  "Accounts: where a person keeps money, and the transfers between them.

   An account is a map of :id, :name, :initial-cents, which is what it had
   before its first entry, negative when the person owed the bank, :removed?,
   and the :card when it is a credit card. A removed one still names old
   entries. With its position, as fintrack.ledger.card tells it, it also has
   what it has today."
  (:require
   [fintrack.ledger.card :as card]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.money :as money]
   [fintrack.service.fields :as fields]
   [fintrack.text :as text]))

(def ^:private max-name 40)

(def fields
  "The fields of an account. What is absent stays empty, and `check` reports
   it."
  {:name          (fields/default fields/text "")
   :initial-cents (fields/default fields/integer 0)
   :card          (fields/optional card/draft)})

(def draft
  "Reads what a person writes about an account."
  (fields/object fields))

(defn check
  "Returns what a person writes about an account, without the spaces around its
   name, or the failure with the names of the invalid fields.
   - written: a map of :name, :initial-cents and, for a credit card, :card"
  [written]
  (let [account-name (text/strip (:name written))]
    (check/accept
     (concat (map #(vector % false) (some-> (:card written) card/failures))
             [["name" (check/text? max-name account-name)]
              ["initial_cents" (<= (- money/max-amount)
                                   (:initial-cents written)
                                   money/max-amount)]])
     (entry/present (assoc written :name account-name)))))

(defn statement-card
  "Returns the card whose statements pay the entries of an account, or nil. A
   removed card has none: its entries go back to being paid one by one.
   - account: the account"
  [account]
  (let [{:keys [removed? card]} account]
    (when-not removed? card)))

(defn by-name
  "Returns which account a name means, in lower case. A person who removes an
   account can create it again with the same name: the current one then wins.
   - accounts: the accounts"
  [accounts]
  (reduce (fn [found {:keys [id] :as account}]
            (update found (text/lower (:name account)) #(or % id)))
          {}
          (sort-by (comp boolean :removed?) accounts)))

(defn shown
  "Returns an account as the service tells it.
   - account: the account, with its position or not"
  [account]
  (dissoc account :scheduled-cents))

;; Transfers

(def transfer-fields
  "The fields of a transfer. What is absent stays empty, and `check-transfer`
   reports it."
  {:from         (fields/optional check/link)
   :to           (fields/optional check/link)
   :amount-cents (fields/default fields/integer 0)
   :date         (fields/optional fields/date)
   :note         (fields/default fields/text "")})

(def transfer-draft
  "Reads what a person writes about a transfer."
  (fields/object transfer-fields))

(defn check-transfer
  "Returns a transfer, without the spaces around its note, or the failure with
   the names of the invalid fields. It is money that a person moves between two
   accounts of their own, and changes neither the income nor the expenses of the
   month.
   - written: a map of :from, :to, :amount-cents, :date and :note"
  [written]
  (let [{:keys [from to amount-cents date]} written

        note (text/strip (:note written))]
    (check/accept
     [["from" (some? from)]
      ["to" (and (some? to) (not= from to))]
      ["amount_cents" (check/amount? amount-cents)]
      ["date" (some? date)]
      ["note" (check/optional-text? check/max-note note)]]
     (assoc written :note note))))
