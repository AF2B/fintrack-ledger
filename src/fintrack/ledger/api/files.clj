(ns fintrack.ledger.api.files
  "Closed months, imported files and the spreadsheets that go out and come in."
  (:require
   [borba.handlers.registry :as registry]
   [borba.railway :as railway]
   [clojure.set :as set]
   [clojure.string :as str]
   [fintrack.calendar :as calendar]
   [fintrack.ledger.api.common :as common]
   [fintrack.ledger.archive :as archive]
   [fintrack.ledger.check :as check]
   [fintrack.ledger.entry :as entry]
   [fintrack.ledger.review :as review]
   [fintrack.ledger.spreadsheet :as spreadsheet]
   [fintrack.ledger.spreadsheet.reading :as reading]
   [fintrack.ledger.store.accounts :as accounts]
   [fintrack.ledger.store.archives :as archives]
   [fintrack.ledger.store.entries :as entries]
   [fintrack.ledger.suggestion :as suggestion]
   [fintrack.result :as result]
   [fintrack.service.file :as file]
   [fintrack.service.http :as http]
   [fintrack.text :as text]))

(def ^:private upload
  "How much the files of a request may have."
  {:kind :bytes :max-body-bytes (common/megabytes 32)})

(def ^:private max-file-name 200)

;; Months

(defmethod registry/handler :ledger.month/close
  [_ {:keys [database clock]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [month (common/month-in-path request)]
       (common/done (archives/close-month! database
                                           owner
                                           month
                                           (common/today clock)))))))

(defmethod registry/handler :ledger.month/reopen
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [month (common/month-in-path request)]
       (common/done (archives/reopen-month! database owner month))))))

;; Spreadsheets that go out

(defn- workbook
  "Returns the answer that is a file with entries to download."
  [{:keys [database clock]}
   owner
   file-name
   listed]
  (file/response
   {:file-name  file-name
    :media-type file/excel
    :purpose    :download
    :content    (spreadsheet/write
                 listed
                 (common/every-category database owner)
                 (accounts/accounts database owner (common/today clock)))}))

(defmethod registry/handler :ledger.month/export
  [_ {:keys [database] :as components}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [month (common/month-in-path request)]
       (workbook components
                 owner
                 (archive/closing-name month)
                 (entries/of-month database owner month))))))

(defmethod registry/handler :ledger.archive/export
  [_ {:keys [database] :as components}]
  (common/owned
   (fn [{:keys [owner]}]
     (workbook components
               owner
               "historico.xlsx"
               (entries/archived database owner)))))

;; History

(defmethod registry/handler :ledger.archive/list
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (archive/history (archives/archives database owner)
                               (archives/totals database owner))))))

(defmethod registry/handler :ledger.archive/clear
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (common/done (archives/clear! database owner)))))

(defmethod registry/handler :ledger.archive/delete
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [id (common/id-of request)]
       (common/done (archives/delete-import! database owner id))))))

(defmethod registry/handler :ledger.archive/entries
  [_ {:keys [database]}]
  (common/owned
   (fn [{:keys [owner]}]
     (http/ok (mapv entry/shown (entries/archived database owner))))))

;; Spreadsheets that come in

(defn- refuse-file
  [{:keys [file-name]} reason]
  (railway/failure :invalid-lines
                   {:lines [{:file file-name :line 0 :column reason}]}))

(defn- last-part
  "Some browsers send the folder too."
  [file-name]
  (text/at-most (subs file-name (inc (or (str/last-index-of file-name "/") -1)))
                max-file-name))

(defn- read-files
  "Reads every file of a request, so that all the problems are told at once.
   Returns the :files, each one with its :file-name and its :entries, and the
   :accounts that their lines were compared with."
  [{:keys [database clock]}
   owner
   request]
  (result/attempt
   [sent (http/files request)
    _    (when (empty? sent) (check/invalid ["files"]))]
    (let [categories (common/every-category database owner)
          known      (accounts/accounts database owner (common/today clock))
          finder     (reading/finder-of
                      {:categories  categories
                       :accounts    known
                       :suggestions (suggestion/learn
                                     (entries/category-uses database owner)
                                     categories)})
          files      (mapv (fn [{:keys [file-name content]}]
                             (let [short-name (last-part file-name)]
                               {:file-name short-name
                                :entries   (reading/read-from finder
                                                              short-name
                                                              content)}))
                           sent)
          refused    (filter railway/left? (map :entries files))]
      (if (empty? refused)
        {:files files :accounts known}
        (railway/failure :invalid-lines
                         {:lines (into []
                                       (mapcat (comp :lines railway/unwrap))
                                       refused)})))))

(defn- check-names
  "Refuses two files with the same name: an import replaces the one that had its
   name, and the first of them would be lost."
  [files]
  (let [repeated (->> (frequencies (map :file-name files))
                      (filter #(< 1 (val %)))
                      (into {}))]
    (when-let [one (first (filter (comp repeated :file-name) files))]
      (refuse-file one
                   (str "outro arquivo deste envio tem o mesmo nome:"
                        " mude um deles")))))

(defmethod registry/handler-body :ledger.archive/import
  [_]
  upload)

(defmethod registry/handler :ledger.archive/import
  [_ {:keys [database clock] :as components}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [{:keys [files]} (read-files components owner request)
                      _               (check-names files)]
       (common/done (archives/import-files!
                     database
                     owner
                     (mapv #(set/rename-keys % {:file-name :name}) files)
                     (common/today clock)))))))

(defn- with-unknown-account
  [{:keys [account note] :as one}]
  (let [unknown (when-not account (reading/unknown-account note))]
    (cond-> one
      unknown (assoc :unknown-account unknown))))

(defn- reviewed
  "Compares the entries of some files with the ones that the owner has."
  [database
   owner
   {:keys [files accounts]}]
  (let [written (mapcat :entries files)
        months  (sort (map entry/month-of written))]
    (if (> (count months) common/max-batch)
      (refuse-file (first files)
                   (str "mais de 5.000 lançamentos: divida em arquivos menores,"
                        " ou importe no Histórico"))
      (mapv with-unknown-account
            (review/review-files
             (mapv :entries files)
             ;; A bank may record a purchase in the month after it, or before.
             (entries/of-months database
                                owner
                                (calendar/add-months (first months) -1)
                                (calendar/add-months (last months) 1))
             accounts)))))

(defmethod registry/handler-body :ledger.entry/review
  [_]
  upload)

;; It records nothing: the person chooses which entries to send.
(defmethod registry/handler :ledger.entry/review
  [_ {:keys [database] :as components}]
  (common/owned
   (fn [{:keys [owner] :as request}]
     (result/attempt [sent  (read-files components owner request)
                      found (reviewed database owner sent)]
       (http/ok {:entries found})))))
