;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.history
  "History-based done handler: keeps completed tasks in the store instead of
   deleting them. The kanban board becomes a timeline: done tasks remain
   queryable via status='done'.

   1. The move goes through the kanban write port
      (hive-spi.kanban.registry/transition!). The host's provider retags the
      entry in place (status done, entry and KG edges kept) and fires the done
      hooks (crystal progress note, done-archive copy).
   2. A move that did not land answers an MCP error, never a success.
   3. Default list excludes done (backward compat); explicit status='done'
      shows history.

   Applied via lifecycle.clj wrap-var!."
  (:require [clojure.data.json :as json]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-spi.kanban.registry :as kanban-registry]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; --- Infrastructure -----------------------------------------------------------

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :kanban/dependency-unavailable {:symbol sym})))

;; --- Helpers ------------------------------------------------------------------

(defn- content-val
  "Get value from content map, trying keyword then string key with default."
  [content k default]
  (or (get content k)
      (get content (name k))
      default))

(defn- mcp-text
  "MCP text response carrying `payload` as JSON, through the host's mcp-json
   when it is loaded."
  [payload]
  (if-let [mcp-json-fn (:ok (resolve-api! 'hive-mcp.tools.core/mcp-json))]
    (mcp-json-fn payload)
    {:type "text" :text (json/write-str payload)}))

;; --- Core: update-in-place done handler ---------------------------------------

(defn move-to-done-with-history!
  "Move task `task-id` to done through the kanban write port
   (hive-spi.kanban.registry/transition!), which retags the entry in place,
   keeps it for history browsing via status='done', and fires the done hooks
   (crystal progress note, done-archive) itself.

   Returns an MCP text response: the slim view of the moved task, or an
   error response (:isError true) when the move did not land: no task id, no
   IKanbanWrite provider, or a write the provider refused. Never a success
   for a write that did not happen.

   Arguments:
     entry     - store entry map (pre-fetched), used for the slim view
     task-id   - Task ID string
     directory - Working directory for scope resolution"
  [entry task-id directory]
  (let [content (:content entry)
        result  (if (and (string? task-id) (not (str/blank? task-id)))
                  (or (r/guard Exception nil
                        (kanban-registry/transition!
                         (cond-> {:task-id task-id :new-status "done"}
                           (string? directory) (assoc :directory directory))))
                      {:err {:error :kanban/move-failed :message "transition! threw"}})
                  {:err {:error :kanban/invalid-task :message "requires a task id"}})]
    (if-let [task (:ok result)]
      (mcp-text {:id       task-id
                 :title    (or (:title task) (content-val content :title nil))
                 :status   "done"
                 :priority (or (:priority task) (content-val content :priority "medium"))})
      (let [{:keys [error message]} (:err result)]
        (log/warn "move-to-done-with-history!: done move not written" task-id error message)
        {:type    "text"
         :text    (str "Done move not written for " task-id ": " error
                       (when message (str " (" message ")")))
         :isError true}))))

;; --- Query done tasks (bypass FOSS limit bottleneck) -------------------------

;; --- List filter: exclude done from default view ------------------------------

(defn filter-done-from-default
  "Parse list-slim MCP JSON response, remove done tasks when no explicit status filter.
   Preserves backward compat: default board shows todo/doing/review only."
  [response]
  (r/rescue response
            (when (and (map? response)
                       (string? (:text response))
                       (not (:isError response)))
              (let [tasks (json/read-str (:text response) :key-fn keyword)]
                (if (vector? tasks)
                  (let [filtered (filterv #(not= "done" (:status %)) tasks)
                        mcp-json-fn (:ok (resolve-api! 'hive-mcp.tools.core/mcp-json))]
                    (if mcp-json-fn
                      (mcp-json-fn filtered)
                      (assoc response :text (json/write-str filtered))))
                  response)))))

(m/=> move-to-done-with-history! [:=> [:cat [:maybe :map] :any :any] ks/McpText])

;; A non-map response falls out of the `when` as nil; a map passes through or
;; comes back re-encoded, so the output is honestly :any.
(m/=> filter-done-from-default [:=> [:cat :any] :any])
