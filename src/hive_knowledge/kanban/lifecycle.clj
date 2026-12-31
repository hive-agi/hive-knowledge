;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.lifecycle
  "Wraps kanban handlers with KG enrichment + history-based done via alter-var-root.
   Same pattern as catchup_enrichment.clj — zero hive-mcp changes.

   Wraps 4 handlers:
   1. handle-mem-kanban-create — enrich-on-create! in future
   2. handle-mem-kanban-move   — ADT-classified effects + KG enrichment
   3. handle-mem-kanban-list-slim — depth enrichment (opt-in) + done filter (default)
   4. consolidated kanban/handle-kanban — var-deref routing (bypasses static capture)

   Effect dispatch: classify-move → MoveEffect ADT → execute-effect! (SRP/OCP).

   Note: The consolidated handler (kanban.clj) captures function VALUES at def time
   via `canonical-handlers`. alter-var-root on individual handlers doesn't reach MCP
   tool calls. Wrap 4 intercepts at the consolidated level and routes list/move/create
   through @#'var-deref to pick up the enriched wrappers."
  (:require [clojure.data.json]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.domain :as domain]
            [hive-knowledge.kanban.enrichment :as enrichment]
            [hive-knowledge.kanban.depth :as depth]
            [hive-knowledge.kanban.epic :as epic]
            [hive-knowledge.kanban.history :as history]
            [hive-knowledge.kanban.read :as kanban-read]
            [taoensso.timbre :as log]
            [hive-knowledge.lifecycle.wrap-var :as wrap]
            [malli.core :as m]))

;; --- Infrastructure -----------------------------------------------------------

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :kanban/dependency-unavailable {:symbol sym})))

(defn- wrap-var!
  "Install a wrapper on `sym` through hive-knowledge.lifecycle.wrap-var.

   Pins the stash key to this namespace's ::original, which is the key the
   running coordinator's wrapped handlers already carry, so adopting the shared
   installer does not make a live image skip its next re-wrap.
   wrapper-fn: (fn [original-fn] -> replacement-fn)."
  [sym meta-key wrapper-fn log-msg]
  (wrap/wrap-var! sym meta-key wrapper-fn log-msg ::original))

(defn- resolve-project-id [directory]
  (when-let [f (:ok (resolve-api! 'hive-mcp.tools.memory.scope/get-current-project-id))]
    (f directory)))

(defn- resolve-task-kind
  "Resolve the TaskKind ADT from the task's tags, read through the kanban
   port (hive-knowledge.kanban.read). An unreadable task is :task/regular;
   a read with no provider is counted there."
  [task-id]
  (r/rescue (domain/task-kind :task/regular)
            (domain/resolve-task-kind (or (:tags (kanban-read/task task-id)) []))))

;; --- Effect Executors (SRP: one fn per MoveEffect variant) -------------------

(defn- check-milestone-completion-async!
  "Check if task completion triggers a milestone 100% event.
   Runs in background — non-blocking, non-halting."
  [task-id]
  (future
    (r/rescue nil
              (when-let [check-fn (:ok (resolve-api!
                                        'hive-knowledge.kanban.milestone/check-milestone-completion!))]
                (check-fn task-id)))))

(defn- execute-done-history!
  "Execute :move/done-history effect. The move itself is the host handler's:
   it retags the entry in place (entry and KG edges kept) and writes title,
   description, append_description, priority, add_tags, remove_tags and the
   claim in the same commit. The entry and KG edges are captured before the
   move so the post-done enrichment can archive the edges; it runs only when
   the host move answered without an error."
  [original-fn params]
  (let [task-id  (:task_id params)
        captured (enrichment/capture-pre-done! task-id)
        response (original-fn params)]
    (when (and captured (map? response) (not (:isError response)))
      (future
        (r/rescue nil
                  (enrichment/enrich-on-done! captured))))
    (check-milestone-completion-async! task-id)
    response))

(defn- execute-standard!
  "Execute :move/standard effect — call original, then enrich in background."
  [original-fn params directory]
  (let [response (original-fn params)]
    (when (and (map? response) (not (:isError response)))
      (future
        (r/rescue nil
                  (let [scope (resolve-project-id directory)]
                    (enrichment/enrich-on-move! (:task_id params) (:new_status params) scope)))))
    response))

(defn- execute-cascade!
  "Execute :move/cascade effect — standard move + epic cascade in background."
  [original-fn params directory]
  (let [response (original-fn params)]
    (when (and (map? response) (not (:isError response)))
      (future
        (r/rescue nil
                  (let [scope (resolve-project-id directory)]
                    (enrichment/enrich-on-move! (:task_id params) (:new_status params) scope))))
      (future
        (r/rescue nil
                  (epic/cascade-to-doing! (:task_id params) directory original-fn))))
    response))

(defn- execute-effect!
  "Dispatch MoveEffect ADT to the appropriate executor. LSP: uniform processing."
  [effect original-fn params directory]
  (adt-case domain/MoveEffect effect
            :move/done-history (execute-done-history! original-fn params)
            :move/standard     (execute-standard!     original-fn params directory)
            :move/cascade      (execute-cascade!      original-fn params directory)
            :move/none         (original-fn params)))

;; --- Wrap 1: Create -----------------------------------------------------------

(defn- wrap-create [original-fn]
  (fn [params]
    (let [response (original-fn params)]
      ;; Extract task-id from response, enrich in background
      (r/rescue nil
                (when (and (map? response) (not (:isError response)))
                  (future
                    (r/rescue nil
                              (let [title     (:title params)
                                    directory (:directory params)
                                    scope     (resolve-project-id directory)
                                    ;; Extract task-id from response text
                                    text      (:text response)
                                    task-id   (when (string? text)
                                                (r/rescue nil
                                                          (let [data (clojure.data.json/read-str text :key-fn keyword)]
                                                            (or (:id data)
                                                                (when (string? data) data)))))]
                                (when (and task-id title)
                                  (enrichment/enrich-on-create! task-id title scope)))))))
      response)))

;; --- Wrap 2: Move (ADT-classified effect dispatch) ---------------------------

(defn- wrap-move [original-fn]
  (fn [params]
    (let [task-id    (:task_id params)
          new-status (:new_status params)
          directory  (:directory params)
          kind       (resolve-task-kind task-id)
          effect     (domain/classify-move task-id new-status kind)]
      (execute-effect! effect original-fn params directory))))

;; --- Wrap 3: List (depth + done filter) ---------------------------------------

(defn- wrap-list
  "Every status, done included, goes through the hive-mcp list handler: it
   pushes the status tag to the store and reads the whole scoped board
   (plan/whole-board), so the limit=100 bottleneck the old done bypass worked
   around is gone. That bypass (history/query-done-tasks) resolved the removed
   hive-mcp.knowledge-graph.facade and answered [] for every done list
   (kanban [KANBAN-DONE-LIST-EMPTY])."
  [original-fn]
  (fn [params]
    (let [response       (original-fn params)
          has-status?    (some? (:status params))
          include-depth? (:include_depth params)]
      (cond-> response
        (not has-status?) (history/filter-done-from-default)
        include-depth?    (depth/enrich-list-response)))))

;; --- Wrap 4: Consolidated handler (var-deref routing) ------------------------

(defn- wrap-consolidated [original-fn]
  (fn [{:keys [command] :as params}]
    (case (keyword command)
      ;; Route through wrapped vars (deref picks up alter-var-root wrappers)
      :list   (@(requiring-resolve 'hive-mcp.tools.memory-kanban/handle-mem-kanban-list-slim) params)
      (:move
       :update) (@(requiring-resolve 'hive-mcp.tools.memory-kanban/handle-mem-kanban-move) params)
      :create (@(requiring-resolve 'hive-mcp.tools.memory-kanban/handle-mem-kanban-create) params)
      ;; Everything else (status, sync, plan-to-kanban, batch-update, help): pass through
      (original-fn params))))

;; --- Server hot-swap (bypass frozen middleware chain) -------------------------

(defn- hot-swap-server-handler!
  "Replace the kanban handler in the live MCP server's tools atom.
   The server stores middleware-wrapped handlers at startup — alter-var-root
   alone doesn't reach them. This rebuilds the middleware chain around the
   wrapped var and swaps it into the live tools atom."
  []
  (r/rescue nil
            (when-let [ctx-atom (:ok (resolve-api! 'hive-mcp.server.core/server-context-atom))]
              (when-let [context @ctx-atom]
                (when-let [tools-atom (:tools context)]
                  (let [current-entry (get @tools-atom "kanban")
                        enriched-handler (fn [params]
                                           (@(requiring-resolve
                                              'hive-mcp.tools.consolidated.kanban/handle-kanban)
                                            params))
                        wrap-retry    (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-retry))
                        wrap-async    (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-async))
                        wrap-norm     (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-normalize))
                        wrap-compress (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-compress))
                        wrap-async-pb (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-async-piggyback))
                        wrap-mem-pb   (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-memory-piggyback))
                        wrap-cu-pb    (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-catchup-piggyback))
                        wrap-pb       (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-piggyback))
                        wrap-ctx      (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-context))
                        wrap-resp     (:ok (resolve-api! 'hive-mcp.server.routes/wrap-handler-response))
                        wrapped (cond-> enriched-handler
                                  wrap-retry    wrap-retry
                                  wrap-async    (#(wrap-async % "kanban"))
                                  wrap-norm     wrap-norm
                                  wrap-compress wrap-compress
                                  wrap-async-pb wrap-async-pb
                                  wrap-mem-pb   wrap-mem-pb
                                  wrap-cu-pb    wrap-cu-pb
                                  wrap-pb       wrap-pb
                                  wrap-ctx      wrap-ctx
                                  wrap-resp     wrap-resp)]
                    (swap! tools-atom assoc "kanban" (assoc current-entry :handler wrapped))
                    (log/info "kanban-lifecycle: hot-swapped kanban handler in live server tools atom")
                    true))))))

;; --- Public Wiring Entry Point ------------------------------------------------

(defn wrap-kanban-with-kg-enrichment!
  "Wrap kanban handlers with KG enrichment + history-based done.
   Idempotent via metadata guards. Called from post-init hook."
  []
  ;; Wrap individual handlers first (order matters — consolidated routes through these)
  (wrap-var!
   'hive-mcp.tools.memory-kanban/handle-mem-kanban-create
   ::create-enriched?
   wrap-create
   "kanban-lifecycle: wrapped handle-mem-kanban-create for KG enrichment")

  (wrap-var!
   'hive-mcp.tools.memory-kanban/handle-mem-kanban-move
   ::move-enriched?
   wrap-move
   "kanban-lifecycle: wrapped handle-mem-kanban-move for ADT-classified effects + KG enrichment")

  (wrap-var!
   'hive-mcp.tools.memory-kanban/handle-mem-kanban-list-slim
   ::list-enriched?
   wrap-list
   "kanban-lifecycle: wrapped handle-mem-kanban-list-slim for depth + done filter")

  ;; Wrap consolidated handler var — needed for internal callers (forge, batch-update)
  (wrap-var!
   'hive-mcp.tools.consolidated.kanban/handle-kanban
   ::consolidated-enriched?
   wrap-consolidated
   "kanban-lifecycle: wrapped consolidated handle-kanban for var-deref routing")

  ;; Hot-swap the live server handler (bypasses frozen middleware chain)
  (hot-swap-server-handler!))

(m/=> wrap-kanban-with-kg-enrichment! [:=> [:cat] [:maybe :boolean]])
