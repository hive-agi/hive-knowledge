;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.live
  "Production source ports for the task-timeline read model, and the
   extension fns `:tl/timeline` / `:tl/evolution`.

   Wiring, and why each seam sits where it does:

   - The board is the hive-spi kanban read facade (`hive-spi.kanban.registry`),
     a leaf dependency of this repo, so it is an ordinary require. The facade
     resolves its provider on every call, so a provider registered later (the
     host's `CoreKanban`, a test stub) is what the next read answers from, and
     with no provider at all the reads are simply empty.
   - The mutation trail and the done-archive live in the HOST
     (`hive-mcp.memory.temporal`, `hive-knowledge.done-archive` reaches a
     Datahike store) and are resolved late and guarded: an absent host or an
     uninitialised archive is an ABSENT SOURCE, never a load failure. The load
     path of this namespace must stay host-free (no_host_require_test).
   - Creation/start stamps are not part of the SPI Task, so when a provider
     does not attach them the entry's own content is read through the guarded
     host facade. A missing stamp leaves the event out; it never fails a
     timeline.

   Every reader is injectable (`readers`), which is the whole test strategy:
   the suite hands in thunks and never needs a host, a board or a store."
  (:require [clojure.string :as str]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.task-timeline.core :as core]
            [hive-knowledge.task-timeline.ports :as ports]
            [hive-knowledge.task-timeline.schema :as s]
            [hive-knowledge.task-timeline.time :as t]
            [malli.core :as m])
  (:import [java.time YearMonth ZoneId]))

;; =============================================================================
;; Bounds
;; =============================================================================

(def default-max-ids
  "Most task ids one timeline call fans out over (a mutation read is one store
   query per id)."
  64)

(def default-max-rows
  "Most archive rows one scope read pulls back before the id filter cuts them."
  200)

(def default-board-limit
  "Most board rows one scope read pulls back. The evolution aggregate is a
   month histogram, not an inventory, so this is deliberately modest."
  1000)

(def default-window
  "Window used by `:tl/evolution` when the caller names none (months, back from
   the current month)."
  "6m")

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def ^:private statuses
  {"todo"      :todo
   "inprogress" :inprogress
   "doing"     :inprogress
   "in-progress" :inprogress
   "inreview"  :inreview
   "review"    :inreview
   "done"      :done})

(defn- ->status
  "A public or storage status spelling as the schema's keyword, else nil."
  [s]
  (when s (get statuses (str/lower-case (str s)))))

;; =============================================================================
;; Kanban source
;; =============================================================================

(defn- entry
  "A provider Task -> schema/KanbanEntry. Unknown keys are tolerated; a stamp
   the provider did not attach stays absent."
  [{:keys [id title project status created started] :as task}]
  (when (and (string? id) (not (str/blank? id)))
    (into {:id id}
          (filter (comp some? val))
          {:title   title
           :scope   (or project (:scope task))
           :status  (->status status)
           :created created
           :started started})))

(defn- stamps-from-content
  "Guarded host read: {:created :started} from the stored entry's content, or
   nil when the host, the facade or the entry are absent."
  [id]
  (rescue nil
    (when-let [get-entry (requiring-resolve 'hive-mcp.vectordb.kanban-facade/get-entry-by-id)]
      (when-let [entry (get-entry id)]
        (when-let [content (requiring-resolve 'hive-mcp.tools.kanban.transitions/entry-content)]
          (let [c (content entry)]
            (select-keys {:created (:created c) :started (:started c)} [:created :started])))))))

(defn- with-stamps
  "`entry` with the content stamps filled in where the provider gave none.
   A no-op when both are already present."
  [e]
  (if (and (:created e) (:started e))
    e
    (merge e (into {} (remove (comp some? val)) (or (stamps-from-content (:id e)) {})))))

(defn- spi-get
  [id]
  (when-let [get-task (rescue nil (requiring-resolve 'hive-spi.kanban.registry/get-task))]
    (get-task id)))

(defn- spi-list
  [query]
  (when-let [list-tasks (rescue nil (requiring-resolve 'hive-spi.kanban.registry/list-tasks))]
    (list-tasks query)))

(defrecord KanbanEntries [read-by-id list-in-scope]
  ports/IKanbanEntries
  (entries-by-id [_ ids]
    (into [] (keep (comp entry read-by-id)) ids))
  (entries-in-scope [_ {:keys [scope]}]
    (let [projects (if (set? scope) (vec scope) [scope])]
      (into []
            (comp (mapcat (fn [project]
                            (or (list-in-scope (cond-> {:limit default-board-limit}
                                                 project (assoc :project-id project)))
                                [])))
                  (keep entry)
                  (keep with-stamps))
            projects))))

(defn kanban-entries
  "The board port over `read-by-id` / `list-in-scope` thunks (defaults: the
   hive-spi kanban facade)."
  ([]
   (->KanbanEntries spi-get spi-list))
  ([read-by-id list-in-scope]
   (->KanbanEntries read-by-id list-in-scope)))

(m/=> kanban-entries [:function
                      [:=> [:cat] [:fn #(satisfies? ports/IKanbanEntries %)]]
                      [:=> [:cat :any :any] [:fn #(satisfies? ports/IKanbanEntries %)]]])

;; =============================================================================
;; Mutation source
;; =============================================================================

(def ^:private mutation-ops
  {:kanban-move   :kanban-move
   :kanban-done   :kanban-done
   :kanban-delete :kanban-delete
   :log-access    :log-access})

(defn- payload
  "The mutation's `:mem-mutation/data` as a map. The trail stores it pr-str'd."
  [raw]
  (cond (map? raw) raw
        (string? raw) (rescue {} (read-string raw))
        :else {}))

(defn- mutation
  "A temporal row -> schema/Mutation, or nil for an op the model does not use."
  [row]
  (let [op  (mutation-ops (:mem-mutation/op row))
        id  (:mem-mutation/entry-id row)
        at  (:mem-mutation/timestamp row)
        {:keys [old-status new-status]} (payload (:mem-mutation/data row))]
    (when (and op (string? id) (some? at))
      (into {:task-id id :op op :at at}
            (filter (comp some? val))
            {:from (->status old-status) :to (->status new-status)}))))

(defn- host-mutations
  "Guarded host read: the mutation rows for one id, or nil."
  [id]
  (rescue nil
    (when-let [query (requiring-resolve 'hive-mcp.memory.temporal/query-mutations)]
      (query id {:limit 50}))))

(defrecord MutationLog [read-mutations]
  ports/IMutationLog
  (mutations-for [_ ids]
    (into [] (comp (mapcat (fn [id] (or (read-mutations id) [])))
                   (keep mutation))
          (take default-max-ids ids))))

(defn mutation-log
  "The mutation port over a one-id `read-mutations` thunk (default: the host
   temporal trail)."
  ([]
   (->MutationLog host-mutations))
  ([read-mutations]
   (->MutationLog read-mutations)))

(m/=> mutation-log [:function
                    [:=> [:cat] [:fn #(satisfies? ports/IMutationLog %)]]
                    [:=> [:cat :any] [:fn #(satisfies? ports/IMutationLog %)]]])

;; =============================================================================
;; Archive source
;; =============================================================================

(defn- archive-row
  [{:keys [done-task/id done-task/title done-task/scope done-task/completed-at
           done-task/archived-at]}]
  (when (and (string? id) (not (str/blank? id)))
    (into {:task-id id}
          (filter (comp some? val))
          {:title title :scope scope
           :completed-at completed-at :archived-at archived-at})))

(defn- host-archived
  "Guarded host read: done-archive rows, newest first. There is no by-id
   filter on that seam, so an id set is cut client-side."
  ([]
   (host-archived {}))
  ([{:keys [limit since]}]
   (rescue nil
     (when-let [query (requiring-resolve 'hive-knowledge.done-archive/query-done-tasks)]
       (query (cond-> {:limit (or limit default-max-rows) :dual-write? false}
                since (assoc :since since)))))))

(defrecord DoneArchive [read-archive]
  ports/IDoneArchive
  (archived-for [_ ids]
    (let [wanted (set ids)]
      (into [] (comp (keep archive-row) (filter (comp wanted :task-id)))
            (or (read-archive) [])))))

(defn done-archive
  "The archive port over a zero-arg `read-archive` thunk (default: the host
   done-archive)."
  ([]
   (->DoneArchive host-archived))
  ([read-archive]
   (->DoneArchive read-archive)))

(m/=> done-archive [:function
                    [:=> [:cat] [:fn #(satisfies? ports/IDoneArchive %)]]
                    [:=> [:cat :any] [:fn #(satisfies? ports/IDoneArchive %)]]])

;; =============================================================================
;; Sources
;; =============================================================================

(defn sources
  "A Sources value from explicit thunks. A nil thunk is an absent source."
  [{:keys [kanban-read kanban-list mutations archive]}]
  (into {}
        (filter (comp some? val))
        {:kanban    (when (and kanban-read kanban-list) (kanban-entries kanban-read kanban-list))
         :mutations (when mutations (mutation-log mutations))
         :archive   (when archive (done-archive archive))}))

(m/=> sources [:=> [:cat :map] ports/Sources])

(defn live-sources
  "Sources over the live seams. Each port is present only when its seam
   resolves; with no host and no provider this is `{}` and every read degrades
   to empty."
  []
  (let [kanban? (boolean (rescue nil (requiring-resolve 'hive-spi.kanban.registry/get-task)))]
    (sources (cond-> {:mutations (when (rescue nil (requiring-resolve 'hive-mcp.memory.temporal/query-mutations))
                          host-mutations)
                      :archive   (when (rescue nil (requiring-resolve 'hive-knowledge.done-archive/query-done-tasks))
                          host-archived)}
               kanban? (assoc :kanban-read spi-get :kanban-list spi-list)))))

(m/=> live-sources [:=> [:cat] ports/Sources])

;; =============================================================================
;; Windows
;; =============================================================================

(def ^:private window-units
  {"d" :days "w" :weeks "m" :months "y" :years})

(defn window->months
  "A window (`\"6m\"`, `\"30d\"`, `\"2w\"`, `\"1y\"`) -> [from-month to-month],
   inclusive, ending at `now-ms`'s month in `zone`. Nil when unparseable or
   non-positive."
  ([window] (window->months window nil (System/currentTimeMillis)))
  ([window zone now-ms]
   (let [w (some-> window str/trim str/lower-case)
         [n unit] (when-let [[_ n unit] (re-matches #"^(\d{1,4})([dwmy])$" (or w ""))]
                    [(parse-long n) (window-units unit)])]
     (when (and n (pos? n))
       (let [end   (YearMonth/from (.atZone (java.time.Instant/ofEpochMilli (long now-ms))
                                            (ZoneId/of (or zone "UTC"))))
             start (case unit
                     :days   (YearMonth/from (.atZone (.minusSeconds
                                                       (java.time.Instant/ofEpochMilli (long now-ms))
                                                       (* n 86400))
                                                     (ZoneId/of (or zone "UTC"))))
                     :weeks  (YearMonth/from (.atZone (.minusSeconds
                                                       (java.time.Instant/ofEpochMilli (long now-ms))
                                                       (* n 604800))
                                                     (ZoneId/of (or zone "UTC"))))
                     :months (.minusMonths end n)
                     :years  (.minusYears end n))]
         [(str start) (str end)])))))

(m/=> window->months [:function
                      [:=> [:cat :any] [:maybe [:vector s/Month]]]
                      [:=> [:cat :any [:maybe :string] :int] [:maybe [:vector s/Month]]]])

;; =============================================================================
;; Extension fns
;; =============================================================================

(defn- refusal
  [error message]
  {:error error :message message})

(defn timeline
  "`:tl/timeline` — one task's timeline.

   Params: {:task_id s, :dedupe-window-ms n?, :sources Sources?}
   -> schema/Timeline, or {:error kw :message s}."
  [{:keys [task_id task-id dedupe-window-ms sources srcs]}]
  (let [id (or task_id task-id)]
    (cond
      (not (and (string? id) (not (str/blank? id))))
      (refusal :tl/missing-task-id "timeline requires task_id")

      :else
      (let [sources (or sources srcs (live-sources))
            result  (core/timeline sources id
                                   (cond-> {} dedupe-window-ms (assoc :dedupe-window-ms dedupe-window-ms)))]
        (or result
            (refusal :tl/not-found (str "No board entry, mutation or archive row for task " id)))))))

(m/=> timeline [:=> [:cat :map] [:or s/Timeline [:map [:error :keyword] [:message :string]]]])

(defn evolution
  "`:tl/evolution` — a scope's month-window aggregate.

   Params: {:project_id s|#{s}, :from \"YYYY-MM\"?, :to \"YYYY-MM\"?,
            :window \"6m\"?, :zone s?, :sources Sources?}
   -> schema/Evolution, or {:error kw :message s}."
  [{:keys [project_id project-id scope from to window zone sources srcs]}]
  (let [scope (or project_id project-id scope)
        [w-from w-to] (when window (window->months window zone (System/currentTimeMillis)))
        from (or from w-from)
        to   (or to w-to)]
    (cond
      (not (or (and (string? scope) (not (str/blank? scope)))
               (and (set? scope) (seq scope) (every? #(and (string? %) (not (str/blank? %))) scope))))
      (refusal :tl/missing-scope "evolution requires project_id (or a non-empty scope set)")

      (not (and from to (m/validate s/Month from) (m/validate s/Month to)))
      (refusal :tl/bad-window
               (str "evolution requires a month window: from/to as YYYY-MM, or window like \"6m\""
                    " (got " (pr-str {:from from :to to :window window}) ")"))

      :else
      (let [query (cond-> {:scope scope :from from :to to}
                    zone (assoc :zone zone))]
        (core/evolution (or sources srcs (live-sources)) query
                        {})))))

(m/=> evolution [:=> [:cat :map] [:or s/Evolution [:map [:error :keyword] [:message :string]]]])
