;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.distill.ledger
  "The per-day crystallizer-call ledger behind a port, so the per-day cap
   survives a restart.

   Port: `ILedgerStore` (load-ledger, save-ledger!). Adapters:
     - `memory-store`  an atom; tests and hosts without a disk.
     - `file-store`    one EDN file, written atomically (temp file + move).
   The live wiring picks the file store (hive-knowledge.distill.live).

   On disk the day is the UTC date, {:utc-date \"2026-12-07\" :count 3}, so
   the file reads plainly; in memory it is the UTC day number of
   distill.schema/Ledger. A file that is missing, unreadable or malformed
   loads as nil (no spend recorded), never as an error."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [hive-knowledge.distill.crystallize :as cz]
            [hive-knowledge.distill.schema :as ds]
            [malli.core :as m])
  (:import [java.nio.file AtomicMoveNotSupportedException CopyOption Files
            StandardCopyOption]
           [java.time Instant LocalDate ZoneOffset]))

;; =============================================================================
;; Port
;; =============================================================================

(defprotocol ILedgerStore
  "Where the per-day ledger is kept."
  (load-ledger [this] "The stored ledger (distill.schema/Ledger) or nil.")
  (save-ledger! [this ledger] "Store `ledger`; returns it."))

(def LedgerStore
  "A value implementing ILedgerStore."
  [:fn {:error/message "should implement ILedgerStore"}
   #(satisfies? ILedgerStore %)])

;; =============================================================================
;; Pure: on-disk shape and merging
;; =============================================================================

(def DiskLedger
  "The ledger as the file stores it: the UTC date and the calls spent on it."
  [:map [:utc-date :string] [:count nat-int?]])

(defn ->disk
  "Pure: `ledger` with its UTC day number written as a UTC date."
  [ledger]
  {:utc-date (str (LocalDate/ofEpochDay (long (:day ledger))))
   :count    (:count ledger)})

(m/=> ->disk [:=> [:cat ds/Ledger] DiskLedger])

(defn <-disk
  "Pure: the ledger a file value describes, or nil when it is not a
   well-formed DiskLedger."
  [v]
  (when (m/validate DiskLedger v)
    (try {:day   (.toEpochDay (LocalDate/parse ^String (:utc-date v)))
          :count (:count v)}
         (catch Exception _ nil))))

(m/=> <-disk [:=> [:cat :any] [:maybe ds/Ledger]])

(defn utc-date
  "Pure: the UTC date (yyyy-MM-dd) of epoch millis `now-ms`."
  [now-ms]
  (str (.toLocalDate (.atOffset (Instant/ofEpochMilli now-ms) ZoneOffset/UTC))))

(m/=> utc-date [:=> [:cat :int] :string])

(defn merge-ledgers
  "Pure: today's ledger at `now-ms` from the in-process `mine` and the
   stored `theirs`, each rolled to today; the higher count wins, so loading
   the store never lowers a spend already counted."
  [mine theirs now-ms]
  (let [a (cz/ledger-today mine now-ms)
        b (cz/ledger-today theirs now-ms)]
    (if (>= (:count a) (:count b)) a b)))

(m/=> merge-ledgers [:=> [:cat [:maybe ds/Ledger] [:maybe ds/Ledger] :int] ds/Ledger])

;; =============================================================================
;; Adapters
;; =============================================================================

(defrecord MemoryLedgerStore [a]
  ILedgerStore
  (load-ledger [_] @a)
  (save-ledger! [_ ledger] (reset! a ledger)))

(defn memory-store
  "An in-memory ledger store, optionally seeded with `ledger`."
  ([] (memory-store nil))
  ([ledger] (->MemoryLedgerStore (atom ledger))))

(m/=> memory-store [:function
                    [:=> [:cat] LedgerStore]
                    [:=> [:cat [:maybe ds/Ledger]] LedgerStore]])

(defn- read-file
  [path]
  (let [f (io/file path)]
    (when (.isFile f)
      (try (<-disk (edn/read-string (slurp f)))
           (catch Exception _ nil)))))

(defn- write-file!
  [path ledger]
  (let [f   (.getAbsoluteFile (io/file path))
        dir (.getParentFile f)
        _   (.mkdirs dir)
        tmp (java.io.File/createTempFile "distill-ledger" ".tmp" dir)]
    (spit tmp (pr-str (->disk ledger)))
    (try
      (Files/move (.toPath tmp) (.toPath f)
                  (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING]))
      (catch AtomicMoveNotSupportedException _
        (Files/move (.toPath tmp) (.toPath f)
                    (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))))
    ledger))

(defrecord FileLedgerStore [path]
  ILedgerStore
  (load-ledger [_] (read-file path))
  (save-ledger! [_ ledger] (write-file! path ledger)))

(defn file-store
  "A ledger store over the EDN file at `path` (created on first save)."
  [path]
  (->FileLedgerStore (str path)))

(m/=> file-store [:=> [:cat :string] LedgerStore])

(defn default-path
  "Where the live ledger file goes when config names none."
  []
  (str (System/getProperty "user.home") "/.config/hive-mcp/distill-ledger.edn"))

(m/=> default-path [:=> [:cat] :string])
