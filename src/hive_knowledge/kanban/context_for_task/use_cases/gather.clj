;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.use-cases.gather
  "Railway-oriented orchestration for context-for-task.

   Public surface:
     (gather-one   ports task)  -> Result<TaskContextResult, ContextError>
     (gather-batch ports input) -> Result<{:results … :errors … :stats …},
                                         ContextError>

   W2 introduced explicit Result threading via `r/let-ok`. W3 routes
   `gather-one` through the data-driven interceptor pipeline in
   `hive-knowledge.kanban.context-for-task.events.pipeline` so each
   step emits observability events and the chain is reorderable. The
   legacy direct path is preserved as `gather-one-direct` for tests
   that want to bypass the pipeline.

   Partial-failure policy (batch): per-task slot is a typed Result. Failed
   slots do not abort siblings; both successes and errors are surfaced via
   `:results` / `:errors` keyed by task-id, with a `:stats` summary."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.events.pipeline :as pipeline]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.context-for-task.scoring :as scoring]
            [hive-knowledge.kanban.context-for-task.types :as t]
            [hive-weave.parallel :as wp]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Constants
;; =============================================================================

(def default-deref-ms
  "Per-step async deref budget. Milvus cold-path is 7-10s; 15s leaves jitter.
   Not `^:const` so tests may rebind via `with-redefs`."
  15000)

(def context-ttl-ms 600000)

(def batch-concurrency 4)
(def batch-task-timeout-ms 30000)

;; =============================================================================
;; Step primitives — each returns Result<value, ContextError>
;; =============================================================================

(defn- await-step
  "Deref a future with a typed timeout. On timeout returns
   (err :ctx/timeout {:step …}); on completion wraps value in r/ok.
   `nil` values are normalized to `default`."
  [step-key f timeout-ms default]
  (let [sentinel ::timeout
        v        (deref f timeout-ms sentinel)]
    (cond
      (= v sentinel) (t/err-timeout {:step step-key :timeout-ms timeout-ms})
      (nil? v)       (r/ok default)
      :else          (r/ok v))))

(defn- safe-call
  "Invoke `(thunk)` returning Result. Throwables become a typed err."
  [err-fn thunk]
  (try
    (r/ok (thunk))
    (catch Throwable t
      (err-fn {:cause (.getMessage t)
               :class (.getName (class t))}))))

(defn- step-extract
  "Pure: keyword extraction. Always succeeds."
  [task]
  (r/ok (scoring/extract-keywords (:title task) (:description task))))

(defn- step-search
  "Async memory search via port. Returns Result<[hit], ContextError>."
  [{:keys [memory-search]} keywords scope]
  (let [f (future (r/guard Throwable nil
                           (p/search memory-search keywords scope)))]
    (await-step :search-memory f default-deref-ms [])))

(defn- step-enrich
  "Async file enrichment via port. Returns Result<map|nil, ContextError>."
  [{:keys [enrichment]} paths keywords scope]
  (if (empty? paths)
    (r/ok nil)
    (let [f (future (r/guard Throwable nil
                             (p/enrich enrichment paths keywords scope)))]
      (await-step :enrich-files f default-deref-ms nil))))

(defn- step-store
  "Persist context batch via port. Returns Result<{cat→ctx-id}, ContextError>."
  [{:keys [context-store]} task-id entries enrichment]
  (safe-call t/err-store-failed
             #(let [batch (cond-> {}
                            (seq entries)
                            (assoc :task-memory
                                   {:data   entries
                                    :tags   #{"task-ctx" task-id}
                                    :ttl-ms context-ttl-ms})
                            enrichment
                            (assoc :task-enrichment
                                   {:data   (select-keys enrichment
                                                         [:summary :ctx-refs :l1 :l2 :l3])
                                    :tags   #{"task-ctx" task-id}
                                    :ttl-ms context-ttl-ms}))]
                (if (seq batch)
                  (p/put-batch! context-store batch)
                  {}))))

;; =============================================================================
;; gather-one — single-task pipeline
;; =============================================================================

(defn- ->task-record
  "Coerce input map into a Task record. Returns Result."
  [task]
  (cond
    (nil? task)  (t/err-empty-input {:reason "task is nil"})
    (instance? hive_knowledge.kanban.context_for_task.types.Task task) (r/ok task)
    (map? task)  (t/make-task task)
    :else        (t/err-empty-input {:reason "task must be a map or Task record"})))

(defn gather-one-direct
  "W2 implementation: explicit `r/let-ok` chain (no event pipeline).
   Retained for tests that need to assert legacy behavior independently
   from the W3 interceptor walk."
  [ports task]
  (r/let-ok [task-rec (->task-record task)
             kws      (step-extract task-rec)]
    (let [scope      (:scope task-rec)
          file-hints (or (:file-hints task-rec) [])
          all-paths  (vec (distinct (concat (:file-paths kws) file-hints)))]
      (r/let-ok [memory-results    (step-search ports (:keywords kws) scope)
                 enrichment-result (step-enrich ports all-paths (:keywords kws) scope)
                 ranked            (r/ok (scoring/merge-and-rank
                                          memory-results enrichment-result (:keywords kws)))
                 ctx-refs          (step-store ports
                                               (or (:id task-rec) "unknown")
                                               (:entries ranked)
                                               enrichment-result)]
        (let [summary (scoring/render-summary (or (:title task-rec) "untitled")
                                              (:entries ranked)
                                              (:kg-node-ids ranked))
              result  (t/->TaskContextResult
                       ctx-refs
                       (:kg-node-ids ranked)
                       summary
                       (quot (count summary) 4)
                       {:memory-count  (count memory-results)
                        :enriched?     (boolean enrichment-result)
                        :kg-seed-count (count (:kg-node-ids ranked))
                        :file-paths    all-paths
                        :keyword-count (count (:keywords kws))
                        :tag-count     (count (:tags kws))})]
          (log/info "gather-one-direct:" (:id task-rec)
                    "memory=" (count memory-results)
                    "enriched=" (boolean enrichment-result)
                    "kg-seeds=" (count (:kg-node-ids ranked)))
          (r/ok result))))))

(defn gather-one
  "Gather context for a single kanban task via the W3 interceptor pipeline.

   Inputs:
     ports — map of {:memory-search :enrichment :context-store [:kg-gather]}
     task  — Task record OR map with {:id :title :description :scope :file-hints}

   Returns: Result<TaskContextResult, ContextError>

   The full pipeline ctx (events + timings) is attached to the Result
   as metadata under `:ctx`."
  [ports task]
  (r/let-ok [task-rec (->task-record task)]
    (pipeline/run ports task-rec)))

;; =============================================================================
;; gather-batch — partial-failure aggregator
;; =============================================================================

(defn- partition-results
  "Split [[id Result] …] into {:ok {id val} :err {id err}}."
  [pairs]
  (reduce (fn [acc [id res]]
            (cond
              (r/ok? res)  (assoc-in acc [:ok id]  (:ok res))
              (r/err? res) (assoc-in acc [:err id] res)
              :else        (assoc-in acc [:err id]
                                     (t/err-search-failed
                                      {:reason "non-Result returned"
                                       :id id}))))
          {:ok {} :err {}}
          pairs))

(defn- compute-shared-kg
  "Compute shared KG subgraph from union of all seed nodes via port.
   Returns plain map (graceful failure → empty subgraph)."
  [{:keys [kg-gather]} all-ids scope]
  (if (or (nil? kg-gather) (empty? all-ids))
    {:nodes #{} :edges []}
    (or (r/guard Throwable {:nodes #{} :edges []}
                 (p/gather kg-gather all-ids scope))
        {:nodes #{} :edges []})))

(defn gather-batch
  "Gather context for multiple kanban tasks with partial-failure semantics.

   Inputs:
     ports — port bundle (see gather-one)
     input — {:tasks [{:id :title :description}] :scope :file-hints}

   Returns: Result<{:results {task-id → TaskContextResult}
                    :errors  {task-id → ContextError}
                    :stats   {:total :ok-count :err-count :shared-kg-nodes}},
                   ContextError>"
  [ports {:keys [tasks scope file-hints]}]
  (if (empty? tasks)
    (t/err-empty-input {:reason "tasks vector empty or nil"})
    (let [pairs (wp/bounded-pmap
                 {:concurrency batch-concurrency
                  :timeout-ms  batch-task-timeout-ms}
                 (fn [task]
                   (let [task-rec (or (when (instance?
                                             hive_knowledge.kanban.context_for_task.types.Task
                                             task) task)
                                      (assoc task :scope scope :file-hints file-hints))
                         res      (gather-one ports task-rec)]
                     [(:id task) res]))
                 tasks)
          ;; bounded-pmap may surface nil for timed-out slots
          pairs* (->> pairs
                      (remove nil?)
                      (map (fn [[id res]]
                             (if res
                               [id res]
                               [id (t/err-timeout {:step :batch-slot
                                                   :task-id id})]))))
          {oks :ok errs :err} (partition-results pairs*)
          all-seed-ids (->> (vals oks)
                            (mapcat :kg-node-ids)
                            (remove nil?)
                            distinct
                            vec)
          shared-kg    (compute-shared-kg ports all-seed-ids scope)]
      (log/info "gather-batch:" (count tasks) "tasks"
                "ok=" (count oks)
                "err=" (count errs)
                "shared-kg-nodes=" (count (:nodes shared-kg #{})))
      (r/ok {:results oks
             :errors  errs
             :stats   {:total           (count tasks)
                       :ok-count        (count oks)
                       :err-count       (count errs)
                       :shared-kg-nodes (count (:nodes shared-kg #{}))}}))))

;; =============================================================================
;; Façade unwrap helpers — preserve legacy wire shape
;; =============================================================================

(defn unwrap-one
  "Unwrap a gather-one Result into the legacy single-task wire shape.
   Returns the legacy map verbatim on :ok; on :err returns a fallback map
   that callers can still consume (`:error` key surfaces the tag)."
  [result]
  (if (r/ok? result)
    (let [v (:ok result)]
      {:ctx-refs       (:ctx-refs v)
       :kg-node-ids    (:kg-node-ids v)
       :summary        (:summary v)
       :token-estimate (:token-estimate v)
       :stats          (:stats v)})
    {:ctx-refs       {}
     :kg-node-ids    []
     :summary        ""
     :token-estimate 0
     :stats          {:error (:error result)
                      :error-data (dissoc result :error)}}))

(defn unwrap-batch
  "Unwrap a gather-batch Result into the legacy batch wire shape:
   {task-id → {:ctx-refs :kg-node-ids :summary :token-estimate}}."
  [result]
  (if (r/ok? result)
    (->> (:ok result)
         :results
         (map (fn [[id v]]
                [id {:ctx-refs       (:ctx-refs v)
                     :kg-node-ids    (:kg-node-ids v)
                     :summary        (:summary v)
                     :token-estimate (:token-estimate v)}]))
         (into {}))
    {}))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private TaskIn
  "A Task record or a plain task map; nil and non-maps are rejected on the
   error track (:ctx/empty-input), so they are admitted here."
  :any)

(def ^:private OneResult
  "Result<TaskContextResult, ContextError>."
  [:or [:map [:ok [:fn {:error/message "should be a TaskContextResult"}
                   #(instance? hive_knowledge.kanban.context_for_task.types.TaskContextResult %)]]]
   ks/ContextError])

(m/=> gather-one-direct [:=> [:cat ks/Ports TaskIn] OneResult])

(m/=> gather-one [:=> [:cat ks/Ports TaskIn] OneResult])

(m/=> gather-batch
      [:=> [:cat ks/Ports [:maybe [:map [:tasks {:optional true} [:maybe [:sequential :map]]]]]]
       [:or [:map [:ok [:map [:results :map] [:errors :map]
                        [:stats [:map [:total nat-int?] [:ok-count nat-int?]
                                 [:err-count nat-int?] [:shared-kg-nodes nat-int?]]]]]]
        ks/ContextError]])

(m/=> unwrap-one [:=> [:cat ks/Result] ks/LegacyContext])

(m/=> unwrap-batch [:=> [:cat ks/Result] ks/BatchContext])
