;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task
  "Zero-LLM-token context gathering per kanban task.

   W2 (2026-04-28): the orchestrator is now a Result-aware façade that
   delegates to `hive-knowledge.kanban.context-for-task.use-cases.gather`.
   Public wire shape preserved — callers continue to receive plain maps
   shaped `{:ctx-refs :kg-node-ids :summary :token-estimate :stats}` for
   single tasks and `{task-id → {…}}` for batches.

   Pipeline (now Railway-Oriented):
   1. Extract keywords from task title + description
   2. Parallel: memory search (port) + file enrichment (port)
   3. Merge + dedup by entry ID, re-rank by keyword overlap
   4. Store via context-store port with TTL
   5. Render compressed summary (≤3000 chars / ~750 tokens)

   Token budget: ~750 tokens output. 0 LLM tokens consumed."
  (:require [hive-knowledge.kanban.context-for-task.adapters :as adapters]
            [hive-knowledge.kanban.context-for-task.use-cases.gather :as gather]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Public API: Single Task
;; =============================================================================

(defn context-for-task
  "Gather context for a single kanban task. Zero LLM tokens.

   Input:  {:task-id str, :task-title str, :task-description str,
            :scope str, :file-hints [str]}
   Output: {:ctx-refs {cat→ctx-id}, :kg-node-ids [str],
            :summary str, :token-estimate int, :stats {…}}"
  [{:keys [task-id task-title task-description scope file-hints]}]
  (let [ports  (adapters/default-ports)
        task   {:id          task-id
                :title       task-title
                :description task-description
                :scope       scope
                :file-hints  (or file-hints [])}
        result (gather/gather-one ports task)]
    (gather/unwrap-one result)))

;; =============================================================================
;; Public API: Batch (shared KG subgraph)
;; =============================================================================

(defn batch-context-for-tasks
  "Gather context for multiple kanban tasks with shared KG subgraph.

   Input:  {:tasks [{:id, :title, :description}], :scope str, :file-hints [str]}
   Output: {task-id → {:ctx-refs, :kg-node-ids, :summary, :token-estimate}}"
  [{:keys [tasks scope file-hints]}]
  (when (seq tasks)
    (let [ports  (adapters/default-ports)
          input  {:tasks      tasks
                  :scope      scope
                  :file-hints (or file-hints [])}
          result (gather/gather-batch ports input)]
      (gather/unwrap-batch result))))

;; =============================================================================
;; Result-returning entry points (preferred for new callers)
;; =============================================================================

(defn context-for-task!
  "Result-returning variant of `context-for-task`. Returns
   Result<TaskContextResult, ContextError>."
  [{:keys [task-id task-title task-description scope file-hints]}]
  (gather/gather-one (adapters/default-ports)
                     {:id          task-id
                      :title       task-title
                      :description task-description
                      :scope       scope
                      :file-hints  (or file-hints [])}))

(defn batch-context-for-tasks!
  "Result-returning variant of `batch-context-for-tasks`. Returns
   Result<{:results :errors :stats}, ContextError>."
  [{:keys [tasks scope file-hints]}]
  (gather/gather-batch (adapters/default-ports)
                       {:tasks      tasks
                        :scope      scope
                        :file-hints (or file-hints [])}))

(m/=> context-for-task [:=> [:cat [:maybe :map]] ks/LegacyContext])

(m/=> batch-context-for-tasks [:=> [:cat [:maybe :map]] [:maybe ks/BatchContext]])

(m/=> context-for-task! [:=> [:cat [:maybe :map]] ks/Result])

(m/=> batch-context-for-tasks! [:=> [:cat [:maybe :map]] ks/Result])
