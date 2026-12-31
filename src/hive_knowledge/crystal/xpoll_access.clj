;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.crystal.xpoll-access
  "Cross-pollination inputs: record a cross-project read, find the entries
   that carry such records.

   The host announces every single-entry read under :memory.entry/accessed
   (hive-mcp.tools.memory.crud.retrieve/announce-access!) and attaches no
   behaviour. This namespace owns the behaviour (plan KG-LIFECYCLE, D5):

   Collect   `record-decision`  pure: must this read write an xpoll tag?
   Pipeline  `make-recorder`    off the read thread, bounded, drop when busy
   Boundary  `host-log-access!` the host's existing analytics path
                                (memory log_access), which writes the tag.

   And for the :ch/c scan, `candidate-queries` / `scan-candidates` read the
   entries a project's xpoll tag sits on wherever they are in the store, plus
   the newest entries, bounded."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.crystal.lifecycle-schema :as ls]
            [malli.core :as m]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent ArrayBlockingQueue RejectedExecutionException
            ThreadFactory ThreadPoolExecutor TimeUnit]))

;; =============================================================================
;; Collect: the pure decision
;; =============================================================================

(def xpoll-prefix "xpoll:project:")

(defn xpoll-tag
  "The tag that records a read of an entry from PROJECT-ID."
  [project-id]
  (str xpoll-prefix project-id))

(defn- real-project? [p]
  (and (string? p) (not (str/blank? p)) (not= "global" p)))

(defn record-decision
  "Pure: answer {:id :tag :accessing-project-id :directory} when the read
   ANNOUNCEMENT is a cross-project read whose tag the entry does not carry
   yet, nil otherwise. Same rule as the host's log_access: the reader's
   project is a real project (not blank, not \"global\") and differs from the
   entry's project."
  [{:keys [id tags entry-project-id accessing-project-id directory]}]
  (when (and id
             (real-project? accessing-project-id)
             (not= accessing-project-id entry-project-id))
    (let [tag (xpoll-tag accessing-project-id)]
      (when-not (some #{tag} tags)
        {:id                   id
         :tag                  tag
         :accessing-project-id accessing-project-id
         :directory            directory}))))

;; =============================================================================
;; Pipeline: bounded, off the read thread
;; =============================================================================

(def default-capacity
  "Recordings waiting for the worker before a new one is dropped."
  64)

(defn- daemon-factory [thread-name]
  (reify ThreadFactory
    (newThread [_ r]
      (doto (Thread. ^Runnable r ^String thread-name)
        (.setDaemon true)))))

(defn bounded-executor
  "One daemon worker thread with a queue of CAPACITY. A submit past the
   queue is rejected (the caller drops it); nothing queues without limit."
  [capacity]
  (ThreadPoolExecutor. 1 1 60 TimeUnit/SECONDS
                       (ArrayBlockingQueue. (int capacity))
                       ^ThreadFactory (daemon-factory "hive-knowledge-xpoll-access")
                       (java.util.concurrent.ThreadPoolExecutor$AbortPolicy.)))

(defn make-recorder
  "A read handler. RECORD! is called with a `record-decision` on EXECUTOR's
   worker, never on the read thread. A decision already waiting or running
   for the same [id tag] is not queued twice. Answers :queued, :dropped
   (worker busy, queue full), :pending (same recording in flight) or nil
   (nothing to record)."
  [{:keys [record! executor]}]
  (let [in-flight (atom #{})]
    (fn [announcement]
      (when-let [decision (record-decision announcement)]
        (let [k [(:id decision) (:tag decision)]]
          (if (contains? (first (swap-vals! in-flight conj k)) k)
            :pending
            (try
              (.execute ^ThreadPoolExecutor executor
                        ^Runnable (fn []
                                    (try (record! decision)
                                         (catch Throwable t
                                           (log/warn t "xpoll access recording failed" (:id decision)))
                                         (finally (swap! in-flight disj k)))))
              :queued
              (catch RejectedExecutionException _
                (swap! in-flight disj k)
                (log/debug "xpoll access recording dropped: worker busy" (:id decision))
                :dropped))))))))

;; =============================================================================
;; Boundary: the host analytics path
;; =============================================================================

(defn host-log-access!
  "Record DECISION through the host's existing `memory log_access` handler,
   which re-reads the entry and writes the xpoll tag only when it is still
   absent (and counts the access). Answers nil when the host is absent."
  [{:keys [id directory]}]
  (when-let [log-access (rescue nil (requiring-resolve
                                     'hive-mcp.tools.memory.analytics/handle-log-access))]
    (log-access {:id id :directory directory})))

(defonce ^:private default-recorder
  (delay (make-recorder {:record!  host-log-access!
                         :executor (bounded-executor default-capacity)})))

(defn handle-access
  "Handler registered as :memory.entry/accessed. Decides on the read thread
   (pure, no IO) and records off it through the host analytics path."
  [announcement]
  (@default-recorder announcement))

;; =============================================================================
;; The :ch/c candidate scan
;; =============================================================================

(defn candidate-queries
  "Pure: the store reads (hive-spi query-entries opts) of one cross-pollination
   scan for PROJECT-ID, each bounded by LIMIT: the entries carrying this
   project's xpoll tag, wherever they sit in the store, then the newest
   entries. A project that is not real gets only the second read."
  [project-id limit]
  (cond-> []
    (real-project? project-id)
    (conj {:tags [(xpoll-tag project-id)] :limit limit :include-expired? false})
    true
    (conj {:limit limit :include-expired? false :order-by [:updated :desc]})))

(defn scan-candidates
  "Run `candidate-queries` through QUERY (opts -> entries) and answer the
   distinct entries, first read first, at most LIMIT. A read that fails or
   answers no sequence counts as no entries."
  [query project-id limit]
  (->> (candidate-queries project-id limit)
       (mapcat (fn [opts]
                 (let [rows (rescue nil (query opts))]
                   (if (and (sequential? rows) (every? map? rows)) rows []))))
       (reduce (fn [[seen acc :as state] e]
                 (if (contains? seen (:id e))
                   state
                   [(conj seen (:id e)) (conj acc e)]))
               [#{} []])
       second
       (take limit)
       vec))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> xpoll-tag [:=> [:cat :string] :string])
(m/=> record-decision [:=> [:cat ls/AccessAnnouncement] [:maybe ls/AccessRecord]])
(m/=> bounded-executor [:=> [:cat pos-int?] [:fn #(instance? ThreadPoolExecutor %)]])
(m/=> make-recorder [:=> [:cat [:map [:record! ifn?] [:executor :any]]] ifn?])
(m/=> host-log-access! [:=> [:cat ls/AccessRecord] :any])
(m/=> handle-access [:=> [:cat ls/AccessAnnouncement] ls/AccessOutcome])
(m/=> candidate-queries [:=> [:cat [:maybe :string] nat-int?] [:vector :map]])
(m/=> scan-candidates [:=> [:cat ifn? [:maybe :string] nat-int?] [:vector :map]])
