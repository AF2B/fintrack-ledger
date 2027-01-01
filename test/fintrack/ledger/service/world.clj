(ns fintrack.ledger.service.world
  "What the tests of the whole service say again and again. Every test is about
   somebody new, so that they can run together."
  (:require
   [fintrack.identifier :as identifier]
   [fintrack.service.testing :as testing])
  (:import
   (java.time Clock Instant ZoneOffset)))

(set! *warn-on-reflection* true)

(def today
  "The day of every test."
  "2026-04-15")

(def tomorrow
  "The day after it."
  "2026-04-16")

(def unknown-id
  "An identifier that names nothing."
  "00000000-0000-7000-8000-000000000000")

(def ^:private ^:dynamic *address* nil)

(def ^:private fixed-clock
  (Clock/fixed (Instant/parse (str today "T12:00:00Z")) ZoneOffset/UTC))

(defn with-service
  "Runs the tests of a namespace with the service answering.
   - run-tests: what runs them"
  [run-tests]
  (testing/serving
   {:source      "fintrack/ledger/config.edn"
    :environment {"DATABASE_URL" (or (System/getenv "TEST_DATABASE_URL")
                                     (throw (ex-info "no TEST_DATABASE_URL"
                                                     {})))}
    :change      #(-> %
                      (update :ig/system dissoc :fintrack/clock)
                      (assoc-in [:ig/system :service/components :clock]
                                fixed-clock))}
   (fn [{:keys [address]}]
     (binding [*address* address]
       (run-tests)))))

(defn somebody
  "Returns a person who has nothing yet."
  []
  (testing/new-person *address*))

;; Asking

(defn fetch
  "Returns what an address tells.
   - person: who asks
   - path: the address"
  [person path]
  (testing/data (testing/ask person :get path)))

(defn status
  "Asks for something and returns the status of the answer.
   - person: who asks
   - method: the method
   - path: the address
   - body: what to send (optional)"
  ([person method path]
   (:status (testing/ask person method path)))
  ([person method path body]
   (:status (testing/ask person method path body))))

(defn refusal
  "Asks for something and returns the status and the code of the answer.
   - person: who asks
   - method: the method
   - path: the address
   - body: what to send (optional)"
  ([person method path]
   (testing/refusal (testing/ask person method path)))
  ([person method path body]
   (testing/refusal (testing/ask person method path body))))

(defn refused-fields
  "Asks for something and returns the status of the answer and the fields that
   it names.
   - person: who asks
   - method: the method
   - path: the address
   - body: what to send (optional)"
  ([person method path]
   (testing/refused-fields (testing/ask person method path)))
  ([person method path body]
   (testing/refused-fields (testing/ask person method path body))))

(defn once
  "Sends a request that has a name, so that it counts once.
   - person: who sends
   - path: the address
   - request-key: the name of the request
   - body: what to send"
  [person path request-key body]
  (testing/ask person :post path body {"Idempotency-Key" (str request-key)}))

(defn new-key
  "Returns the name of a request."
  []
  (str (identifier/create)))

(defn file-at
  "Returns the bytes that an address tells.
   - person: who asks
   - path: the address"
  ^bytes [person path]
  (:body (testing/ask person :get path)))

;; What to send

(defn entry
  "Returns an entry.
   - description: what it is
   - category: the code of its category
   - direction: entrada or saida
   - amount: how much, in cents
   - day: when"
  [description category direction amount day]
  {:description  description
   :category     category
   :direction    direction
   :amount_cents amount
   :date         day
   :note         ""})

(defn entry-in
  "Returns an entry of an account.
   - account: the identifier of the account
   - direction: entrada or saida
   - amount: how much, in cents
   - day: when"
  [account direction amount day]
  (assoc (entry "x" "outro" direction amount day) :account account))

(defn recurring
  "Returns an expense that repeats every month.
   - description: what it is
   - amount: how much, in cents
   - day: the day of the month"
  [description amount day]
  {:description  description
   :category     "moradia"
   :direction    "saida"
   :amount_cents amount
   :day          day
   :note         ""})

(defn transfer
  "Returns a transfer.
   - from: the account that pays
   - to: the account that receives
   - amount: how much, in cents
   - day: when"
  [from to amount day]
  {:from from :to to :amount_cents amount :date day :note ""})

(defn card
  "Returns a credit card that owes nothing.
   - card-name: its name
   - closing-day: when its statement closes
   - due-day: when its statement is due"
  [card-name closing-day due-day]
  {:name          card-name
   :initial_cents 0
   :card          {:closing_day closing-day :due_day due-day}})

;; Acting

(defn create
  "Creates something and returns its identifier.
   - person: who creates
   - path: the address
   - body: what to create"
  [person path body]
  (:id (testing/data (testing/ask person :post path body))))

(defn record
  "Records an entry and returns its identifier.
   - person: who records
   - one: the entry"
  [person one]
  (create person "/transactions" one))

(defn purchase
  "Records an expense of one real today and returns its identifier.
   - person: who records"
  [person]
  (record person (entry "Geladeira" "outro" "saida" 100 today)))

(defn account
  "Creates an account and returns its identifier.
   - person: whose it is
   - account-name: its name
   - initial: what it starts with, in cents"
  [person account-name initial]
  (create person "/accounts" {:name account-name :initial_cents initial}))

(defn category
  "Creates a category and returns its code.
   - person: whose it is
   - label: its name"
  [person label]
  (create person "/categories" {:label label :icon ""}))

(defn close
  "Closes a month and returns the status of the answer.
   - person: whose it is
   - month: the month"
  [person month]
  (status person :post (str "/months/" month "/close")))

(defn reopen
  "Reopens a month and returns the status of the answer.
   - person: whose it is
   - month: the month"
  [person month]
  (status person :post (str "/months/" month "/reopen")))

(defn apply-in
  "Records the recurring entries of a month, and returns how many were new.
   - person: whose they are
   - path: all of them, or a single one
   - month: the month"
  [person path month]
  (:created (testing/data (testing/ask person
                                       :post
                                       (str path "/apply?month=" month)))))

(defn import-files
  "Imports files as history and returns the status of the answer.
   - person: whose they are
   - files: pairs of a name and a content"
  [person files]
  (:status (testing/send-files person "/archives" files)))

;; Looking

(defn month
  "Returns a month.
   - person: whose it is
   - query: the month, with the filters that come after it"
  [person query]
  (fetch person (str "/transactions?month=" query)))

(defn paths-of
  "Returns the addresses of the entries of a month.
   - person: whose they are
   - query: the month"
  [person query]
  (mapv #(str "/transactions/" (:id %)) (:transactions (month person query))))

(defn ids-of
  "Returns the identifiers of the entries of a month.
   - person: whose they are
   - query: the month"
  [person query]
  (mapv :id (:transactions (month person query))))

(defn count-of
  "Returns how many entries a month has.
   - person: whose they are
   - query: the month"
  [person query]
  (:count (month person query)))

(defn balances
  "Returns what each account has, by name.
   - person: whose they are"
  [person]
  (into {} (map (juxt :name :balance_cents)) (fetch person "/accounts")))
