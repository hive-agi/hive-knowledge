(ns hive-knowledge.hivemind.digest.adapters
  "Adapter layer: the clock, memo, config and scheduler the digest service
   runs on. Each is a record or type implementing one port, and each owns its
   own state, so two service instances (or a test and the live addon) never
   share a queue, a cache or a shutdown flag.

   PoolScheduler bounds every thread it uses:
     workers  fixed threads over a bounded queue; a full queue rejects
     calls    the model call runs on its own fixed pool with a queue of the
              same size; a hung provider holds a thread until its HTTP
              timeout, and a call finding pool and queue full is refused,
              never spawned"
  (:require [hive-dsl.bounded-atom :refer [bounded-atom bput! bget]]
            [hive-knowledge.hivemind.digest.ports :as ports]
            [hive-knowledge.host.llm :as llm]
            [malli.core :as m]
            [taoensso.timbre :as log])
  (:import [java.util.concurrent ArrayBlockingQueue Callable ExecutionException
            Future RejectedExecutionException ThreadFactory
            ThreadPoolExecutor ThreadPoolExecutor$AbortPolicy TimeUnit
            TimeoutException]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; ---------------------------------------------------------------------------
;; Clock

(defrecord SystemClock []
  ports/IClock
  (now-ms [_] (System/currentTimeMillis)))

;; ---------------------------------------------------------------------------
;; Memo

(defrecord BoundedMemo [store]
  ports/IMemo
  (recall [_ key] (when key (bget store key)))
  (remember! [_ key text] (bput! store key text) text))

(defn bounded-memo
  "An LRU memo with a TTL."
  ([] (bounded-memo {}))
  ([{:keys [max-entries ttl-ms] :or {max-entries 256 ttl-ms 3600000}}]
   (->BoundedMemo (bounded-atom {:max-entries max-entries :ttl-ms ttl-ms
                                 :eviction-policy :lru}))))

(m/=> bounded-memo [:function [:=> [:cat] :map] [:=> [:cat [:maybe :map]] :map]])

;; ---------------------------------------------------------------------------
;; Config

(defrecord HostConfig [path]
  ports/IConfigSource
  (current-config [_]
    (try
      (let [c (llm/get-in-config path)]
        (if (map? c) c {}))
      (catch Throwable host-unreachable
        (log/debug host-unreachable "hivemind digest: config unreadable at" path "; using {}")
        {}))))

;; ---------------------------------------------------------------------------
;; Scheduler

(defn- daemon-factory [prefix]
  (reify ThreadFactory
    (newThread [_ r]
      (doto (Thread. ^Runnable r ^String prefix)
        (.setDaemon true)))))

(defn- pool ^ThreadPoolExecutor [n queue-cap prefix]
  (doto (ThreadPoolExecutor. (int n) (int n) 30 TimeUnit/SECONDS
                             (ArrayBlockingQueue. (int queue-cap))
                             ^ThreadFactory (daemon-factory prefix)
                             (ThreadPoolExecutor$AbortPolicy.))
    (.allowCoreThreadTimeOut true)))

(defrecord PoolScheduler [^ThreadPoolExecutor workers ^ThreadPoolExecutor calls open]
  ports/IScheduler
  (schedule! [_ f]
    (if-not @open
      :rejected
      (try
        (.execute workers ^Runnable f)
        :queued
        (catch RejectedExecutionException queue-full
          (log/debug "hivemind digest: job queue full; job refused" (ex-message queue-full))
          :rejected))))

  (call-within [_ timeout-ms f]
    (let [^Future fut (try (.submit calls ^Callable f)
                           (catch RejectedExecutionException pool-saturated
                             (log/debug "hivemind digest: every call thread is busy; call skipped"
                                        (ex-message pool-saturated))
                             nil))]
      (when fut
        (try
          (.get fut (long timeout-ms) TimeUnit/MILLISECONDS)
          (catch TimeoutException timed-out
            (log/debug "hivemind digest: model call abandoned after" timeout-ms "ms"
                       (ex-message timed-out))
            (.cancel fut true)
            (.remove calls ^Runnable fut)
            nil)
          (catch ExecutionException e
            (throw (or (.getCause e) e)))))))

  (open? [_] @open)

  (shutdown! [_]
    (reset! open false)
    (.shutdownNow workers)
    (.shutdownNow calls)
    nil))

(defn pool-scheduler
  "A PoolScheduler with `workers` job threads over a queue of `queue-cap`, and
   `call-threads` model-call threads with a queue of the same size (a
   SynchronousQueue would refuse a call racing a thread that has just
   finished)."
  ([] (pool-scheduler {}))
  ([{:keys [workers queue-cap call-threads] :or {workers 2 queue-cap 16 call-threads 2}}]
   (->PoolScheduler (pool workers queue-cap "hivemind-digest-worker")
                    (pool call-threads call-threads "hivemind-digest-call")
                    (atom true))))

(m/=> pool-scheduler [:function [:=> [:cat] :map] [:=> [:cat [:maybe :map]] :map]])
