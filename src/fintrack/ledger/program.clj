(ns fintrack.ledger.program
  "The program of the service: what it is called, and where its configuration
   is."
  (:gen-class)
  (:require
   [fintrack.service.program :as program]))

(def service
  "The service, as a program with several of them takes it."
  {:name    "ledger"
   :summary "Entries, accounts, cards, closed months and the history"
   :config  "fintrack/ledger/config.edn"})

(defn -main
  "Runs the service alone.
   - arguments: the words of the command line"
  [& arguments]
  (program/start {:version "development" :services [service]} arguments))
