;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.events.pipeline
  "Interceptor pipeline for context-for-task.

   The orchestrator is a vector of interceptor steps walked by
   `hive.events.interceptor/execute`. Each step's `:before` reads the
   shared pipeline context, computes, and writes back. If any step
   surfaces an error (set `:error`), subsequent `:before` fns are
   skipped — the chain short-circuits gracefully through `:after`.

   Context shape:
     {:coeffects {:ports :task :scope :file-hints}
      :state     {:keywords :file-paths :memory :enrichment
                  :ranked :ctx-refs :summary}
      :result    TaskContextResult | nil
      :error     ContextError      | nil
      :events    [[:context/<step>-(started|completed|failed) {…}] …]
      :timings   {step-key ms}}"
  (:require [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.context-for-task.scoring :as scoring]
            [hive-knowledge.kanban.context-for-task.types :as t]
            [hive.events.interceptor :as i]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Tunables
;; =============================================================================

(def step-deref-ms
  "Per-async-step deref budget. Not ^:const so tests can rebind."
  15000)

(def context-ttl-ms 600000)

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- emit
  [ctx ev]
  (update ctx :events (fnil conj []) ev))

(defn- error?
  [ctx]
  (some? (:error ctx)))

(defn- record-timing
  [ctx step-key ms]
  (assoc-in ctx [:timings step-key] ms))

(defn- await-or-timeout
  "Deref a future; on timeout return [:timeout] sentinel; else [:ok value]."
  [f timeout-ms]
  (let [sentinel ::timeout
        v        (deref f timeout-ms sentinel)]
    (if (= v sentinel)
      [:timeout]
      [:ok v])))

(defn wrap-step
  "Wrap a step :before fn with: short-circuit on :error, exception capture,
   timing, and event emission."
  [step-key step-fn]
  (fn [ctx]
    (if (error? ctx)
      ctx
      (let [t0  (System/nanoTime)
            ctx (emit ctx [:context/step-started {:step step-key}])]
        (try
          (let [ctx'    (step-fn ctx)
                elapsed (/ (- (System/nanoTime) t0) 1e6)]
            (-> ctx'
                (record-timing step-key elapsed)
                (emit (if (error? ctx')
                        [:context/step-failed
                         {:step step-key :ms elapsed
                          :error (:error ctx')}]
                        [:context/step-completed
                         {:step step-key :ms elapsed}]))))
          (catch Throwable th
            (let [elapsed (/ (- (System/nanoTime) t0) 1e6)
                  err     (t/err-no-deps {:step  step-key
                                          :cause (.getMessage th)
                                          :class (.getName (class th))})]
              (-> ctx
                  (assoc :error err)
                  (record-timing step-key elapsed)
                  (emit [:context/step-failed
                         {:step step-key :ms elapsed :error err}])))))))))

(defn ->step
  "Build an interceptor for a pipeline step. Convenience over
   `i/->interceptor`."
  [step-key step-fn]
  (i/->interceptor
   :id      step-key
   :before  (wrap-step step-key step-fn)))

;; =============================================================================
;; Step implementations
;; =============================================================================

(defn step-extract
  [ctx]
  (let [task (get-in ctx [:coeffects :task])
        kws  (scoring/extract-keywords (:title task) (:description task))
        all-paths (vec (distinct (concat (:file-paths kws)
                                         (or (get-in ctx [:coeffects :file-hints]) []))))]
    (-> ctx
        (assoc-in [:state :keywords]   kws)
        (assoc-in [:state :file-paths] all-paths))))

(defn step-search
  [ctx]
  (let [{:keys [ports scope]} (:coeffects ctx)
        kws  (get-in ctx [:state :keywords :keywords])
        f    (future (r/guard Throwable nil
                              (p/search (:memory-search ports) kws scope)))
        [tag v] (await-or-timeout f step-deref-ms)]
    (case tag
      :timeout (assoc ctx :error (t/err-timeout {:step :search-memory
                                                 :timeout-ms step-deref-ms}))
      :ok      (assoc-in ctx [:state :memory] (vec (or v []))))))

(defn step-enrich
  [ctx]
  (let [{:keys [ports scope]} (:coeffects ctx)
        paths (get-in ctx [:state :file-paths])
        kws   (get-in ctx [:state :keywords :keywords])]
    (if (empty? paths)
      (assoc-in ctx [:state :enrichment] nil)
      (let [f (future (r/guard Throwable nil
                               (p/enrich (:enrichment ports) paths kws scope)))
            [tag v] (await-or-timeout f step-deref-ms)]
        (case tag
          :timeout (assoc ctx :error (t/err-timeout {:step :enrich-files
                                                     :timeout-ms step-deref-ms}))
          :ok      (assoc-in ctx [:state :enrichment] v))))))

(defn step-compute-kg-subgraph
  "Optional: gather a shared KG subgraph for memory hit ids.
   Graceful: failures degrade to an empty subgraph and never set :error."
  [ctx]
  (let [{:keys [ports scope]} (:coeffects ctx)
        gather   (:kg-gather ports)
        seed-ids (->> (get-in ctx [:state :memory] [])
                      (mapv :id)
                      (remove nil?)
                      distinct
                      vec)
        sub      (if (and gather (seq seed-ids))
                   (or (r/guard Throwable {:nodes #{} :edges []}
                                (p/gather gather seed-ids scope))
                       {:nodes #{} :edges []})
                   {:nodes #{} :edges []})]
    (assoc-in ctx [:state :kg-subgraph] sub)))

(defn step-rank
  [ctx]
  (let [memory     (get-in ctx [:state :memory])
        enrichment (get-in ctx [:state :enrichment])
        kws        (get-in ctx [:state :keywords :keywords])
        ranked     (scoring/merge-and-rank memory enrichment kws)]
    (assoc-in ctx [:state :ranked] ranked)))

(defn step-store
  [ctx]
  (try
    (let [task     (get-in ctx [:coeffects :task])
          ports    (get-in ctx [:coeffects :ports])
          ranked   (get-in ctx [:state :ranked])
          enrich   (get-in ctx [:state :enrichment])
          task-id  (or (:id task) "unknown")
          batch    (cond-> {}
                     (seq (:entries ranked))
                     (assoc :task-memory
                            {:data   (:entries ranked)
                             :tags   #{"task-ctx" task-id}
                             :ttl-ms context-ttl-ms})
                     enrich
                     (assoc :task-enrichment
                            {:data   (select-keys enrich
                                                  [:summary :ctx-refs :l1 :l2 :l3])
                             :tags   #{"task-ctx" task-id}
                             :ttl-ms context-ttl-ms}))
          ctx-refs (if (seq batch)
                     (p/put-batch! (:context-store ports) batch)
                     {})]
      (assoc-in ctx [:state :ctx-refs] ctx-refs))
    (catch Throwable th
      (assoc ctx :error (t/err-store-failed {:cause (.getMessage th)})))))

(defn step-render
  [ctx]
  (let [task     (get-in ctx [:coeffects :task])
        ranked   (get-in ctx [:state :ranked])
        ctx-refs (get-in ctx [:state :ctx-refs])
        kws      (get-in ctx [:state :keywords])
        memory   (get-in ctx [:state :memory])
        enrich   (get-in ctx [:state :enrichment])
        paths    (get-in ctx [:state :file-paths])
        title    (or (:title task) (:id task) "untitled")
        summary  (scoring/render-summary title (:entries ranked) (:kg-node-ids ranked))
        result   (t/->TaskContextResult
                  ctx-refs
                  (:kg-node-ids ranked)
                  summary
                  (quot (count summary) 4)
                  {:memory-count  (count memory)
                   :enriched?     (boolean enrich)
                   :kg-seed-count (count (:kg-node-ids ranked))
                   :file-paths    paths
                   :keyword-count (count (:keywords kws))
                   :tag-count     (count (:tags kws))})]
    (-> ctx
        (assoc-in [:state :summary] summary)
        (assoc :result result))))

;; =============================================================================
;; Pipeline definition (data-driven — vector of step keywords)
;; =============================================================================

(def step-impls
  "Map of step-key → step :before fn. Adding a new step is a one-line
   change here plus an entry in `default-pipeline-steps`."
  {:extract-keywords     step-extract
   :search-memory        step-search
   :enrich-files         step-enrich
   :compute-kg-subgraph  step-compute-kg-subgraph
   :rank                 step-rank
   :store                step-store
   :render               step-render})

(def default-pipeline-steps
  "Default pipeline as a vector of step keywords. Reorderable; a different
   ordering still produces a consistent result so long as the dataflow
   prerequisites (extract → rank → render) are honored. The KG subgraph
   step is optional — drop it for a lighter chain."
  [:extract-keywords
   :search-memory
   :enrich-files
   :compute-kg-subgraph
   :rank
   :store
   :render])

(defn pipeline
  "Materialize a pipeline: vector of step keywords → vector of interceptors."
  ([] (pipeline default-pipeline-steps))
  ([step-keys]
   (mapv (fn [k]
           (if-let [f (get step-impls k)]
             (->step k f)
             (throw (ex-info "unknown pipeline step" {:step k}))))
         step-keys)))

;; =============================================================================
;; Public API: execute the pipeline against an initial context
;; =============================================================================

(defn initial-ctx
  "Build the initial pipeline context from ports + task input."
  [ports {:keys [scope file-hints] :as task}]
  {:coeffects {:ports     ports
               :task      task
               :scope     scope
               :file-hints (or file-hints [])}
   :state     {}
   :events    []
   :timings   {}
   :stack     []})

(defn execute-chain
  "Walk the interceptor chain over an initial context. Returns the final
   context map (containing `:result`, `:error`, `:events`, `:timings`)."
  [interceptors ctx0]
  (i/execute (assoc ctx0 :queue interceptors)))

(defn run
  "Convenience: build initial ctx, execute the default pipeline, return Result.

   Returns: `Result<TaskContextResult, ContextError>`.
   The full pipeline ctx (with events + timings) is attached as metadata
   on the result for observability."
  ([ports task] (run ports task default-pipeline-steps))
  ([ports task step-keys]
   (let [ctx0 (initial-ctx ports task)
         ctxN (execute-chain (pipeline step-keys) ctx0)
         res  (cond
                (:error ctxN)  (:error ctxN)
                (:result ctxN) (r/ok (:result ctxN))
                :else          (t/err-no-deps {:reason "pipeline produced no result"}))]
     (log/info "ctx-pipeline:"
               "task=" (get-in ctx0 [:coeffects :task :id])
               "ok?=" (r/ok? res)
               "events=" (count (:events ctxN))
               "ms="     (apply + (vals (:timings ctxN))))
     (with-meta res {:ctx ctxN}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Step [:=> [:cat ks/PipelineCtx] ks/PipelineCtx])

;; Step keys are open at the boundary: `pipeline` throws its own ex-info for an
;; unknown key, and that error path is part of its behaviour.
(def ^:private StepKey :keyword)

(m/=> wrap-step [:=> [:cat :keyword ifn?] ifn?])

(m/=> ->step [:=> [:cat :keyword ifn?] ks/Interceptor])

(m/=> step-extract Step)
(m/=> step-search Step)
(m/=> step-enrich Step)
(m/=> step-compute-kg-subgraph Step)
(m/=> step-rank Step)
(m/=> step-store Step)
(m/=> step-render Step)

(m/=> pipeline
      [:function
       [:=> [:cat] [:vector ks/Interceptor]]
       [:=> [:cat [:sequential StepKey]] [:vector ks/Interceptor]]])

(m/=> initial-ctx
      [:=> [:cat ks/Ports [:maybe :map]]
       [:map [:coeffects [:map [:ports :any] [:task :any] [:scope :any]
                          [:file-hints [:sequential :any]]]]
        [:state [:map-of {:max 0} :any :any]]
        [:events [:vector {:max 0} :any]]
        [:timings [:map-of {:max 0} :any :any]]
        [:stack [:vector {:max 0} :any]]]])

(m/=> execute-chain [:=> [:cat [:sequential ks/Interceptor] :map] :map])

(m/=> run
      [:function
       [:=> [:cat ks/Ports [:maybe :map]] ks/Result]
       [:=> [:cat ks/Ports [:maybe :map] [:sequential StepKey]] ks/Result]])
