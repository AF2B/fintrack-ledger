(ns fintrack.ledger.spreadsheet-test
  (:require
   [borba.railway :as railway]
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [are deftest is testing]]
   [clojure.test.check.clojure-test :as check]
   [clojure.test.check.generators :as gen]
   [clojure.test.check.properties :as prop]
   [fintrack.ledger.account :as account]
   [fintrack.ledger.category :as category]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.sample :as sample]
   [fintrack.ledger.spreadsheet :as spreadsheet]
   [fintrack.ledger.spreadsheet.reading :as reading]
   [fintrack.ledger.suggestion :as suggestion]
   [fintrack.table.writing :as writing])
  (:import
   (java.nio.file Files)))

(set! *warn-on-reflection* true)

(defn- finder
  [own accounts]
  (reading/finder-of {:categories  (category/all own)
                      :accounts    accounts
                      :suggestions (suggestion/learn [] [])}))

(def ^:private plain-finder (finder [] []))

(defn- text-of
  "Returns the content of a file with these lines."
  [lines]
  (.getBytes ^String (str/join (map #(str % "\n") lines)) "UTF-8"))

(defn- read-plain
  "Reads the content of a file of somebody without anything of their own."
  [content]
  (reading/read-from plain-finder "abril.xlsx" content))

(defn- problems-of
  [result]
  (if (railway/left? result)
    (map (juxt :line :column) (:lines (railway/unwrap result)))
    []))

(defn- told
  "Returns what a person sees of an entry."
  [one]
  [(str (:date one))
   (:description one)
   (:category one)
   (entry/signed-amount one)
   (:note one)])

(defn- excel
  "Returns a file of Excel with a sheet of entries."
  [rows]
  (writing/workbook [{:name "Lançamentos" :widths [] :rows rows}]))

(defn- labels
  [& texts]
  (mapv #(vector :label %) texts))

(defn- stored-file
  [file-name]
  (Files/readAllBytes (.toPath (io/file "test/data" file-name))))

;; Files of others

(deftest files-in-many-shapes
  (doseq [one  (edn/read-string (slurp "test/data/files.edn"))
          :let [found (read-plain (text-of (:lines one)))]]
    (testing (:name one)
      (is (= (:problems one []) (problems-of found)))
      (when (:read one)
        (is (= (:read one) (map told found)))))))

(deftest a-file-typed-by-hand
  (let [[heading & rows]
        [(labels "Valor" "Tipo" "Categoria" "Descrição" "Data")
         [[:amount 123456]
          [:label "Saída"]
          [:label "alimentação"]
          [:label "Mercado"]
          [:label "15/04/2026"]]
         []
         (labels "10" "Entrada" "Outro" "Pix" "2026-04-16")]]
    (is (= [["2026-04-15" -123456] ["2026-04-16" 1000]]
           (->> (read-plain (excel (cons heading rows)))
                (map (juxt (comp str :date) entry/signed-amount)))))))

(deftest every-problem-is-told
  (is (= [[3 "Data"] [4 "Descrição"] [4 "Tipo"] [4 "Valor"]]
         (problems-of
          (read-plain
           (excel [(labels "Data" "Descrição" "Categoria" "Tipo" "Valor")
                   (labels "2026-04-01" "ok" "Outro" "Saída" "1")
                   (labels "2026-02-30" "x" "Outro" "Saída" "1")
                   (labels "2026-04-01" "" "" "?" "1,005")]))))))

(deftest an-old-file-of-excel-has-a-sheet-for-each-month
  (is (= [["2026-01-10" "Aluguel" "moradia" -150000 ""]
          ["2026-01-11" "Salário" "salario" 400050 ""]
          ["2026-02-10" "Aluguel" "moradia" -150000 ""]
          ["2026-02-11" "Salário" "salario" 400050 ""]]
         (map told (read-plain (stored-file "months.xls"))))))

(deftest a-problem-tells-its-sheet
  (is (= [{:file "abril.xlsx (Fevereiro)" :line 2 :column "Data"}]
         (:lines (railway/unwrap
                  (read-plain (stored-file "problems.xls")))))))

(deftest a-sum-says-nothing-about-the-sign-of-the-others
  (doseq [sum [";Saldo;-15,00"
               ";Total;-15,00"
               "11/04/2026;Saldo do dia;-15,00"]]
    (is (= [:expense :expense]
           (->> (text-of ["Data;Descrição;Valor"
                          "10/04/2026;Bar;10,00"
                          "11/04/2026;Feira;5,00"
                          sum])
                read-plain
                (map :direction)))
        sum)))

(deftest a-large-file-is-read-in-time
  (let [size 20000]
    (is (= size
           (->> (repeat size "15/04/2026;Compra;Mercado;Saída;1.234,56")
                (cons "Data;Descrição;Categoria;Tipo;Valor")
                text-of
                read-plain
                count)))))

;; What the person has

(deftest the-category-of-the-owner-comes-first
  (let [own (sample/owned-category 1 "Uber")]
    (is (= [(:id own) "transporte"]
           (->> (text-of ["Data;Categoria;Valor"
                          "01/04/2026;uber;1"
                          "02/04/2026;gasolina;2"])
                (reading/read-from (finder [own] []) "a.csv")
                (map :category))))))

(defn- described
  "Returns the description and the note of a line with these ones."
  [description note]
  (->> (text-of ["Data;Descrição;Valor;Obs"
                 (str "10/04/2026;" description ";-1;" note)])
       read-plain
       first
       ((juxt :description :note))))

(deftest a-long-description-goes-to-the-note
  (let [long-one (str/join (repeat 230 "ç"))
        fitting  (subs long-one 0 200)
        full     (str/join (repeat 1000 "n"))]
    (is (= [fitting long-one] (described long-one "")))
    (is (= [fitting (str "x · " long-one)] (described long-one "x")))
    (is (= [fitting full] (described long-one full))
        "what the person wrote comes first")
    (is (= [fitting ""] (described fitting "")))))

(deftest an-account-is-found-by-its-name
  (let [known (finder []
                      [(sample/account 1 "Itaú" true)
                       (sample/account 2 "Itaú" false)
                       (sample/account 3 "Itau" false)
                       (sample/account 4 "Banco velho" true)])]
    (are [cell number note]
         (= [[(some-> number sample/id) note]]
            (->> (text-of ["Data;Descrição;Valor;Conta;Obs"
                           (str "10/04/2026;Mercado;-1;" cell ";obs")])
                 (reading/read-from known "a.csv")
                 (map (juxt :account :note))))
      "Itaú"        2   "obs"
      " ITAÚ "      2   "obs"
      "itau"        3   "obs"
      "banco velho" 4   "obs"
      "Banco-Velho" 4   "obs"
      ""            nil "obs"
      "Nubank"      nil "obs · Conta no arquivo: Nubank"
      "12345-X"     nil "obs")))

(deftest an-unknown-account-is-read-back-from-the-note
  (are [note found] (= found (reading/unknown-account note))
    "Conta no arquivo: Nubank"
    {:name "Nubank" :note ""}

    "obs · Conta no arquivo: Nubank"
    {:name "Nubank" :note "obs"}

    "obs · Categoria no arquivo: Casa · Conta no arquivo: A · B"
    {:name "A · B" :note "obs · Categoria no arquivo: Casa"}

    "obs"                              nil
    ""                                 nil
    "Conta no arquivo: "               nil
    "vi a Conta no arquivo: sumiu"     nil
    ;; It is too long for the name of an account.
    (str "Conta no arquivo: " (str/join (repeat 41 "x"))) nil))

(deftest an-unknown-account-of-a-long-line-is-read-back
  (let [long-one (str/join (repeat 201 "x"))]
    (is (= [{:name "Nubank" :note long-one}]
           (->> (text-of ["Data;Descrição;Valor;Conta"
                          (str "10/04/2026;" long-one ";-1;Nubank")])
                read-plain
                (map (comp reading/unknown-account :note)))))))

;; Any file

(def ^:private violin (sample/owned-category 1 "Violão"))

(def ^:private written-entries
  "Generates entries that a person can write, and the name of their account."
  (gen/tuple
   (sample/texts 20)
   (gen/fmap
    (partial remove railway/left?)
    (gen/vector
     (gen/let [description (sample/texts 60)
               note        (sample/texts 40)
               direction   (gen/elements [:income :expense])
               amount      sample/amounts
               day         (gen/elements (sample/days-from
                                          3000
                                          (sample/date "2020-01-01")))
               account     (gen/elements [nil (sample/id 1) (sample/id 2)])
               category    (gen/elements [(:id violin) "mercado"])]
       (entry/check {:description  description
                     :category     category
                     :direction    direction
                     :amount-cents amount
                     :date         day
                     :note         note
                     :account      account}))
     1
     5))))

(check/defspec a-written-file-reads-back sample/tries
  (prop/for-all
   [[account-name entries] written-entries]
    (let [named    (account/check {:name account-name :initial-cents 0})
          accounts [(sample/account 1 "Outra conta qualquer" false)
                    (sample/account 2
                                    (if (railway/left? named)
                                      "Banco"
                                      (:name named))
                                    false)]
          found    (reading/read-from
                    (finder [violin] accounts)
                    "a.xlsx"
                    (spreadsheet/write entries
                                       (category/all [violin])
                                       accounts))]
      (if (empty? entries)
        (railway/left? found)
        (= entries found)))))

(check/defspec an-accepted-entry-follows-every-rule sample/tries
  (prop/for-all
   [header (gen/elements ["Data;Descrição;Valor"
                          "date,title,amount"
                          "Data;Entrada;Saída"
                          "Data;Categoria;Tipo;Valor;Conta"])
    rows (gen/vector
          (gen/vector (gen/one-of [(gen/elements ["01/04/2026"
                                                  "2026-04-01"
                                                  "-1,00"
                                                  "10"
                                                  "Saída"
                                                  "Total"
                                                  ""])
                                   (sample/texts 8)])
                      0
                      5)
          0
          4)]
    (let [separator (if (str/includes? header ";") ";" ",")
          found     (->> (map #(str/join separator %) rows)
                         (cons header)
                         text-of
                         read-plain)]
      (if (railway/left? found)
        (boolean (seq (problems-of found)))
        (and (seq found)
             (= found (map entry/check found)))))))
