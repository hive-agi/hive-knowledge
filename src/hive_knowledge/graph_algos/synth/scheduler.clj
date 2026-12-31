;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.synth.scheduler
  "ILoopScheduler — registry plus real periodic dispatch behind a measured
   budget.

   `-schedule` admits a loop only when `synth.budget` carries a MEASURED
   entry for it; that entry supplies the period, the per-run ceiling and
   the options the schedule pins. An unmeasured loop is refused with
   :budget/unmeasured and never fires.

   `start!` drives ONE single-threaded ScheduledExecutorService, so runs
   are serialized — which is also what the graph projections require,
   none of them being safe to share across concurrent loops.

   A run that exceeds its :budget-ms is cancelled and its loop SUSPENDED;
   it stops firing until `resume!`. Nothing here auto-starts: a host must
   call `start!` explicitly."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.synth.budget :as budget]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.graph-algos.synth.schema :as s])
  (:import [java.util.concurrent Executors ScheduledExecutorService TimeUnit]))

(defn- run-once!
  "Run one loop under its budget. Over-budget cancels the run and suspends
   the loop. Returns the loop's Result, or an err describing the refusal."
  [registry loop-name extra-opts]
  (let [{:keys [loop budget-ms period-ms opts suspended?]} (get @registry loop-name)]
    (cond
      (nil? loop) (r/err :unknown-loop {:name loop-name})
      suspended?  (r/err :loop/suspended {:name loop-name})
      :else
      (let [merged   (merge opts extra-opts)
            snapshot (or (:snapshot merged) ::live)
            started  (System/currentTimeMillis)
            fut      (future (p/-run loop snapshot merged))
            result   (deref fut budget-ms ::over-budget)
            elapsed  (- (System/currentTimeMillis) started)]
        (if (= ::over-budget result)
          (do
            (future-cancel fut)
            (swap! registry update loop-name assoc
                   :suspended? true
                   :last-run {:at started :elapsed-ms elapsed :over-budget? true})
            (log/warn "synth loop exceeded its budget; suspending"
                      {:loop loop-name :budget-ms budget-ms :elapsed-ms elapsed})
            (r/err :loop/over-budget
                   {:name loop-name :budget-ms budget-ms :elapsed-ms elapsed}))
          (do
            (swap! registry update loop-name assoc
                   :next-fire (+ started (long period-ms))
                   :last-run {:at started :elapsed-ms elapsed
                              :over-budget? false :result result})
            result))))))

(defrecord SynthScheduler [registry executor]
  p/ILoopScheduler
  (-schedule [_ loop cron-expr]
    (let [loop-name (p/-loop-name loop)
          e         (budget/entry loop-name)]
      (if (r/err? e)
        e
        (let [{:keys [period-ms budget-ms opts]} (:ok e)]
          (swap! registry assoc loop-name
                 {:loop       loop
                  :period-ms  period-ms
                  :budget-ms  budget-ms
                  :opts       opts
                  :cron       cron-expr
                  :suspended? false
                  :last-run   nil
                  :next-fire  nil})
          (r/ok {:scheduled loop-name
                 :period-ms period-ms
                 :budget-ms budget-ms})))))
  (-trigger [_ loop-name opts]
    (run-once! registry loop-name opts))
  (-status [_ loop-name]
    (if-let [entry (get @registry loop-name)]
      (r/ok (dissoc entry :loop))
      (r/err :unknown-loop {:name loop-name}))))

(defn make-scheduler
  []
  (->SynthScheduler (atom {}) (atom nil)))

(defn start!
  "Begin periodic dispatch for every loop registered SO FAR. Idempotent.
   Loops scheduled after this call do not fire until a stop!/start! cycle."
  [{:keys [registry executor]}]
  (if @executor
    (r/ok {:already-running true :loops (vec (keys @registry))})
    (let [^ScheduledExecutorService ex (Executors/newSingleThreadScheduledExecutor)]
      (reset! executor ex)
      (doseq [[loop-name {:keys [period-ms]}] @registry]
        (.scheduleAtFixedRate
         ex
         ^Runnable (fn []
                     (try
                       (run-once! registry loop-name nil)
                       (catch Throwable t
                         (log/error t "synth loop threw" {:loop loop-name}))))
         (long period-ms) (long period-ms) TimeUnit/MILLISECONDS))
      (r/ok {:started (vec (keys @registry))}))))

(defn stop!
  "Halt periodic dispatch. Idempotent. In-flight runs are interrupted."
  [{:keys [executor]}]
  (if-let [^ScheduledExecutorService ex @executor]
    (do (.shutdownNow ex)
        (reset! executor nil)
        (r/ok {:stopped true}))
    (r/ok {:stopped false})))

(defn resume!
  "Clear a loop's suspension so it fires again."
  [{:keys [registry]} loop-name]
  (if (contains? @registry loop-name)
    (do (swap! registry update loop-name assoc :suspended? false)
        (r/ok {:resumed loop-name}))
    (r/err :unknown-loop {:name loop-name})))

(defn status-all
  "Every registered loop's entry, minus the loop instance itself."
  [{:keys [registry]}]
  (into {} (map (fn [[k v]] [k (dissoc v :loop)])) @registry))

(def ^:private Status
  "A registry entry as status-all answers it (the loop instance removed)."
  [:map [:period-ms pos-int?] [:budget-ms pos-int?] [:opts :map] [:cron :any]
   [:suspended? :boolean] [:last-run [:maybe :map]] [:next-fire [:maybe :int]]])

(def ^:private LoopName
  [:keyword {:gen/elements [:hits :kcore :nope]}])

(m/=> make-scheduler [:=> [:cat] s/Scheduler])
(m/=> start! [:=> [:cat s/Scheduler]
              (s/ok-of [:or [:map [:already-running [:= true]] [:loops [:vector :keyword]]]
                        [:map [:started [:vector :keyword]]]])])
(m/=> stop! [:=> [:cat s/Scheduler] (s/ok-of [:map [:stopped :boolean]])])
(m/=> resume! [:=> [:cat s/Scheduler LoopName] (s/ok-of [:map [:resumed :keyword]])])
(m/=> status-all [:=> [:cat s/Scheduler] [:map-of :keyword Status]])
