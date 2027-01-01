(ns fintrack.ledger.receipt
  "Receipts: the files that prove an entry. None of them runs code in the page
   that shows it."
  (:require
   [fintrack.ledger.check :as check])
  (:import
   (java.util Arrays)))

(set! *warn-on-reflection* true)

(def max-bytes
  "The largest file: 2 MB."
  (* 2 1024 1024))

(def max-bytes-of-owner
  "What the files of an owner add up to: 20 MB. With it, the backup of
   everything still fits in one request."
  (* 20 1024 1024))

(defn- mark
  [& codes]
  (byte-array (map unchecked-byte codes)))

(def ^:private formats
  "The media type of each format, and the marks that its files have, with the
   place of each one."
  [["image/jpeg" {0 (mark 0xff 0xd8 0xff)}]
   ["image/png" {0 (mark 0x89 0x50 0x4e 0x47 0x0d 0x0a 0x1a 0x0a)}]
   ;; The size of the file is between the two marks: RIFF and WEBP.
   ["image/webp" {0 (mark 0x52 0x49 0x46 0x46)
                  8 (mark 0x57 0x45 0x42 0x50)}]
   ["application/pdf" {0 (mark 0x25 0x50 0x44 0x46 0x2d)}]])

(defn- has-mark?
  [^bytes content [place ^bytes expected]]
  (let [start (int place)
        end   (+ start (alength expected))]
    (and (<= end (alength content))
         (Arrays/equals (Arrays/copyOfRange content start end) expected))))

(defn media-type
  "Returns the name in HTTP of the format of a file, or nil when it is none of
   the accepted ones. What the client says about the file is never trusted.
   - content: the bytes of the file"
  [content]
  (some (fn [[media marks]]
          (when (every? #(has-mark? content %) marks)
            media))
        formats))

(defn check
  "Returns the media type of a file, or the failure with the name of the field.
   - content: the bytes of the file"
  [content]
  (or (media-type content)
      (check/invalid ["receipt"])))
