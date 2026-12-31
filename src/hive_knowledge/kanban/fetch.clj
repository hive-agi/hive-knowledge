;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; hive-knowledge tier and is exposed to hive-mcp via the IAddon
;; multiplexer protocol — hive-mcp never reaches into hive-knowledge.

(ns hive-knowledge.kanban.fetch
  "Auto-enrich kanban-task fetch via the W3 interceptor pipeline.

   Replaces the manual `context-for-task` invocation pattern with a
   single read entry point: fetching a kanban task automatically pulls
   KG-connected memory entries, runs file enrichment, ranks the merged
   set, and returns `{:task <raw-entry> :context <TaskContextResult>}`.

   Cache: the W3 ContextStore adapter already TTL-caches results
   (10 minutes); a second fetch within the window is free.

   Boundary contract:
     - Pure DIP: this ns calls only ports defined in `.ports` and
       protocol methods on the adapters injected via the `ports` map.
     - The FOSS bridge is the `KgFacade` port; its sole adapter
       (`adapters/->resolve-kg-facade-adapter`) does the
       `requiring-resolve` once, in the dedicated seam ns. No FOSS
       symbol appears in this namespace.
     - hive-mcp registers hive-knowledge via IAddon and stays
       oblivious of this ns."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.adapters :as adapters]
            [hive-knowledge.kanban.context-for-task.events.pipeline :as pipeline]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Entry → pipeline-input projection (pure)
;; =============================================================================

(defn- content-val
  "Read a key from a kanban entry's :content map. Tolerates both
   keyword and string keys (the FOSS layer is inconsistent)."
  [content k]
  (or (get content (keyword k))
      (get content (name k))))

(defn- extract-scope-tag
  [entry]
  (->> (:tags entry [])
       (filter #(re-matches #"scope:project:.*" (str %)))
       first))

(defn entry->pipeline-input
  "Project a raw KG entry into the input shape required by
   `pipeline/run`."
  [entry task-id]
  (let [content (or (:content entry) {})]
    {:id          task-id
     :title       (or (content-val content "title") "")
     :description (or (content-val content "description") "")
     :scope       (extract-scope-tag entry)
     :file-hints  []}))

;; =============================================================================
;; Public API — DIP: takes ports, never resolves anything itself
;; =============================================================================

(defn fetch-with-context
  "Fetch a kanban task by id (via injected `:kg-facade` port) and run
   the W3 pipeline.

   Returns:
     - Result `:ok {:task <raw-entry> :context <TaskContextResult>}`
       on full success
     - Result `:ok {:task <raw-entry> :context-error <ContextError>}`
       on graceful pipeline failure (raw task still surfaced)
     - Result `:err :kanban/task-not-found {:task-id …}` if the
       KgFacade returns nil
     - Result `:err :ctx/empty-input` for a non-string task-id"
  ([task-id] (fetch-with-context task-id (adapters/default-ports)))
  ([task-id ports]
   (cond
     (or (nil? task-id) (not (string? task-id)))
     (r/err :ctx/empty-input {:reason "task-id must be a non-empty string"
                              :task-id task-id})

     (nil? (:kg-facade ports))
     (r/err :ctx/no-deps {:reason ":kg-facade port missing from ports bundle"})

     :else
     (if-let [entry (p/get-entry (:kg-facade ports) task-id)]
       (let [task-input (entry->pipeline-input entry task-id)
             ctx-res    (pipeline/run ports task-input)]
         (log/info "kanban-fetch:" task-id "ok?=" (r/ok? ctx-res))
         (if (r/ok? ctx-res)
           (r/ok {:task entry :context (:ok ctx-res)})
           ;; Graceful: raw task always surfaces. Pipeline error is
           ;; carried alongside under :context-error.
           (r/ok {:task entry :context-error ctx-res})))
       (r/err :kanban/task-not-found {:task-id task-id})))))

(defn fetch-batch-with-context
  "Fetch multiple tasks. Per-task failures DO NOT abort siblings.

   Returns Result<{:results {id → enriched-task}
                   :errors  {id → ContextError}
                   :stats   {:total :ok-count :err-count}},
                  ContextError>"
  ([task-ids] (fetch-batch-with-context task-ids (adapters/default-ports)))
  ([task-ids ports]
   (if (or (nil? task-ids) (empty? task-ids))
     (r/err :ctx/empty-input {:reason "task-ids must be non-empty"})
     (let [pairs (mapv (fn [id] [id (fetch-with-context id ports)]) task-ids)
           ok-results  (into {} (keep (fn [[id res]] (when (r/ok? res) [id (:ok res)])) pairs))
           err-results (into {} (keep (fn [[id res]] (when (r/err? res) [id res])) pairs))]
       (r/ok {:results ok-results
              :errors  err-results
              :stats   {:total     (count task-ids)
                        :ok-count  (count ok-results)
                        :err-count (count err-results)}})))))

;; =============================================================================
;; Façade unwrap helper — preserve flat wire shape for tool callers
;; =============================================================================

(defn unwrap-fetch
  "Project a `fetch-with-context` Result into a flat map suitable for
   tool wire output."
  [result]
  (cond
    (r/ok? result)
    (let [v (:ok result)]
      (cond-> {:task (:task v)}
        (:context v)       (assoc :context (:context v))
        (:context-error v) (assoc :context-error (:context-error v))))

    (r/err? result)
    {:error      (:error result)
     :error-data (dissoc result :error)}

    :else
    {:error :ctx/unknown :error-data {:value result}}))

(m/=> entry->pipeline-input [:=> [:cat [:maybe :map] :any] ks/PipelineInput])

(m/=> fetch-with-context
      [:function
       [:=> [:cat :any] ks/Result]
       [:=> [:cat :any ks/Ports] ks/Result]])

(m/=> fetch-batch-with-context
      [:function
       [:=> [:cat [:maybe [:sequential :any]]] ks/Result]
       [:=> [:cat [:maybe [:sequential :any]] ks/Ports] ks/Result]])

(m/=> unwrap-fetch
      [:=> [:cat [:maybe :map]]
       [:or
        [:map [:error :any] [:error-data :any]]
        [:map [:task :any]]]])
