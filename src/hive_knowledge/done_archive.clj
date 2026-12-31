;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.done-archive
  "Done-Archive — persistent archive of completed kanban tasks in Datahike.

   Tasks that move to 'done' in the kanban are archived here BEFORE deletion
   from Chroma. This preserves history for compounding intelligence:
   - 'What did we do last week?'
   - Milestone progress tracking
   - Agent productivity analysis
   - Cross-project done-task search (via Proximum, Phase 3)

   SEPARATE Datahike DB — NOT the shared KG database.
   Schema managed via Datahike norms at hive_knowledge/norms/done-archive/.
   Attributes use :done-task/ prefix (matching norms 001-003).

   SOLID-S: Single Responsibility — done-task archival only.
   SOLID-O: Open for extension — Proximum dual-write hooks.
   CLARITY-A: Performance bounded — queries scoped per project."
  (:require [datahike.api :as d]
            [datahike.norm.norm :as norm]
            [clojure.java.io :as io]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [try-effect* ok? rescue]]
            [hive-knowledge.done-archive.schema :as schema]
            [malli.core :as m])
  (:import [java.util Date UUID]))

;; =============================================================================
;; Connection Management (Separate Datahike DB)
;;
;; Done-archive has its own Datahike database, separate from the KG.
;; Schema is managed via norms at hive_knowledge/norms/done-archive/.
;; =============================================================================

(defn db-path
  "Absolute store path: config services.done-archive.db-path, env HIVE_DONE_ARCHIVE_PATH, else the hive-mcp checkout under user.home."
  []
  (let [configured (or (try
                         (when-let [get-val (requiring-resolve 'hive-mcp.config.core/get-config-value)]
                           (get-val "services.done-archive.db-path"))
                         (catch Throwable _ nil))
                       (System/getenv "HIVE_DONE_ARCHIVE_PATH"))
        raw (if (and (string? configured) (seq configured))
              configured
              (str (System/getProperty "user.home")
                   "/PP/hive/hive-mcp/data/done-archive/datahike"))]
    (.getAbsolutePath (io/file raw))))

(defonce ^:private conn-atom (atom nil))

(defn- make-config
  "Create Datahike configuration for the done-archive database.
   Separate from KG — own file store, own norms, own lifecycle."
  [& [{:keys [backend] path :db-path
       :or {backend :file}}]]
  (let [store-id (UUID/nameUUIDFromBytes (.getBytes "hive-done-archive"))
        file-cfg (fn [] {:store {:backend :file
                                 :path (or path (db-path))
                                 :id store-id}
                         :schema-flexibility :read
                         :index :datahike.index/persistent-set})]
    (case backend
      (:mem :memory) {:store {:backend :memory
                              :id store-id}
                      :schema-flexibility :read
                      :index :datahike.index/persistent-set}
      (file-cfg))))

(defn ensure-conn!
  "Ensure the done-archive Datahike connection is initialized.
   Creates DB if it doesn't exist, applies norms idempotently.
   Returns the connection."
  []
  (when (nil? @conn-atom)
    (let [cfg (make-config)]
      (log/info "Initializing done-archive Datahike store" {:cfg cfg})
      ;; Ensure parent directory exists for file backend
      (when (= :file (get-in cfg [:store :backend]))
        (let [dir (io/file (get-in cfg [:store :path]))]
          (when-not (.exists dir)
            (.mkdirs dir))))
      ;; Create DB if it doesn't exist
      (when-not (d/database-exists? cfg)
        (log/info "Creating new done-archive database" {:cfg cfg})
        ;; Datahike file backend throws if dir exists (even empty) but DB doesn't.
        ;; Remove stale empty dir so create-database can proceed.
        (when (= :file (get-in cfg [:store :backend]))
          (let [dir (io/file (get-in cfg [:store :path]))]
            (when (and (.exists dir) (.isDirectory dir)
                       (empty? (seq (.listFiles dir))))
              (log/debug "Removing stale empty store directory" {:path (.getPath dir)})
              (.delete dir))))
        (let [result (try-effect* :done-archive/create-db (d/create-database cfg))]
          (when-not (ok? result)
            (log/warn "create-database failed, attempting connect anyway" {:result result}))))
      ;; Connect and apply norms
      (let [conn (d/connect cfg)]
        (log/info "Applying done-archive norms" {:path "hive_knowledge/norms/done-archive"})
        (norm/ensure-norms! conn (io/resource "hive_knowledge/norms/done-archive"))
        (reset! conn-atom conn))))
  @conn-atom)

(defn close!
  "Close the done-archive Datahike connection."
  []
  (when-let [c @conn-atom]
    (log/info "Closing done-archive Datahike store")
    (rescue nil
      (d/release c))
    (reset! conn-atom nil)))

(defn reset-conn!
  "NON-DESTRUCTIVE — close current conn and reopen against the SAME on-disk DB.

   Renamed semantics 2026-04-28 — see AXIOM 'Never NUKE Data — Destruction
   Requires Explicit, Loud, Guarded Consent'. Prior impl called
   (d/delete-database cfg), which silently wiped the live done-archive when
   invoked via test fixtures running in the same JVM as the coordinator.
   Destructive wipe lives on delete-database! with :i-mean-it confirm."
  []
  (log/info "Reopening done-archive Datahike store (non-destructive)"
            {:path (db-path)})
  (when-let [c @conn-atom]
    (rescue nil
      (d/release c)))
  (reset! conn-atom nil)
  (ensure-conn!))

(defn delete-database!
  "DESTRUCTIVE — delete the done-archive database from disk. Requires
   `confirm` to be `:i-mean-it`; any other value throws.

   See AXIOM 'Never NUKE Data — Destruction Requires Explicit, Loud,
   Guarded Consent'. Emits high-severity telemetry events before and after
   deletion so an unintended wipe is forensically traceable.

   Test code that needs a fresh persistent done-archive MUST create a temp
   directory and call this only against that temp path, never the production
   data path."
  [confirm]
  (when-not (= confirm :i-mean-it)
    (throw (ex-info "delete-database! requires confirm=:i-mean-it"
                    {:passed-confirm confirm
                     :hint "This call deletes the done-archive database from disk. Pass :i-mean-it explicitly to proceed."
                     :backend :datahike
                     :db-path (db-path)})))
  (log/error "[storage/destruction-fired] done-archive delete-database! invoked"
             {:backend :datahike
              :db-path (db-path)
              :stacktrace (mapv str (.getStackTrace (Throwable.)))})
  (when-let [c @conn-atom]
    (rescue nil
      (d/release c)))
  (let [cfg (make-config)]
    (when (d/database-exists? cfg)
      (d/delete-database cfg)))
  (reset! conn-atom nil)
  (log/error "[storage/destruction-completed] done-archive database deleted"
             {:backend :datahike :db-path (db-path)})
  nil)

(defn reset-schema-state!
  "Reset connection state. For testing only.
   Alias for backward compatibility with tests."
  []
  (reset-conn!))

(defn- transact!
  "Transact data to the done-archive database."
  [tx-data]
  (d/transact (ensure-conn!) tx-data))

(defn- da-query
  "Query the done-archive database."
  [q & inputs]
  (if (seq inputs)
    (apply d/q q (d/db (ensure-conn!)) inputs)
    (d/q q (d/db (ensure-conn!)))))

;; =============================================================================
;; Archive Operations
;; =============================================================================

(defn ->inst
  "Date | Instant | ISO-8601 string (zoned, offset with or without colon) -> Date, else nil."
  [x]
  (cond
    (instance? Date x) x
    (instance? java.time.Instant x) (Date/from x)
    (and (string? x) (seq x))
    (some (fn [parse] (try (Date/from (parse x)) (catch Exception _ nil)))
          [#(.toInstant (java.time.ZonedDateTime/parse %))
           #(.toInstant (java.time.OffsetDateTime/parse %))
           #(.toInstant (java.time.OffsetDateTime/parse
                         % (java.time.format.DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH:mm:ss[.SSS]Z")))
           #(java.time.Instant/parse %)])
    :else nil))

(defn archive-done-task!
  "Archive a completed kanban task to the done-archive Datahike DB.

   Arguments:
     task-data - Map with task fields:
       :id           - Task ID (required, or auto-generated UUID)
       :title        - Task title
       :description  - Task description
       :priority     - Priority (string or keyword)
       :scope        - Project scope (required)
       :agent-id     - Completing agent
       :session-id   - Session ID
       :files        - Vector of file paths
       :tags         - Vector of classification tags
       :duration-ms  - Duration in ms (optional)
       :context      - Optional context/notes string
       :created-at   - Task creation time (Date | Instant | ISO string)
       :started-at   - Task start time (same)
       :completed-at - Done-transition time (same; defaults to archive time)
     opts      - Optional map:
       :dual-write?  - Also write to Proximum (default: true)

   Returns:
     {:archived true :task-id <id>} on success
     {:archived false :error <msg>} on failure"
  [task-data & [opts]]
  (try
    (let [{:keys [id title scope agent-id session-id description priority
                  files tags duration-ms context
                  created-at started-at completed-at]} task-data
          effective-id (or id (str (UUID/randomUUID)))
          now (Date.)
          created (->inst created-at)
          started (->inst started-at)
          tx-data (cond-> {:done-task/id effective-id
                           :done-task/archived-at now
                           :done-task/completed-at (or (->inst completed-at) now)}
                    title       (assoc :done-task/title title)
                    scope       (assoc :done-task/scope scope)
                    agent-id    (assoc :done-task/agent-id agent-id)
                    session-id  (assoc :done-task/session-id session-id)
                    (seq files) (assoc :done-task/files (set files))
                    (seq tags)  (assoc :done-task/tags (set tags))
                    duration-ms (assoc :done-task/duration-ms (long duration-ms))
                    context     (assoc :done-task/context context)
                    created     (assoc :done-task/created-at created)
                    started     (assoc :done-task/started-at started)
                    (and (string? description) (seq description))
                    (assoc :done-task/description description)
                    priority    (assoc :done-task/priority (name priority)))]
      (transact! [tx-data])
      (log/info "Archived done task" {:id effective-id :scope scope})

      ;; Proximum dual-write (optional, graceful degradation)
      (when (:dual-write? opts true)
        (try
          (when-let [index-fn (requiring-resolve 'hive-knowledge.vector.proximum-store/index-done-task!)]
            (index-fn task-data))
          (catch Exception e
            (log/debug "Proximum dual-write skipped:" (.getMessage e)))))

      {:archived true :task-id effective-id})
    (catch Exception e
      (log/warn "Failed to archive done task:" (.getMessage e))
      {:archived false :error (.getMessage e)})))

(defn query-done-tasks
  "Query archived done tasks with filters.

   Arguments:
     opts - Optional map:
       :scope     - Filter by project scope
       :agent-id  - Filter by completing agent
       :since     - java.util.Date — only tasks completed after this time
       :until     - java.util.Date — only tasks completed before this time
       :limit     - Maximum results (default: 50)

   Returns:
     Vector of task entity maps."
  [& [opts]]
  (try
    (let [{:keys [scope agent-id since until limit]
           :or {limit 50}} opts
          where-clauses (cond-> '[[?e :done-task/id ?id]
                                  [?e :done-task/completed-at ?completed]]
                          scope     (into '[[?e :done-task/scope ?scope]])
                          agent-id  (into '[[?e :done-task/agent-id ?agent]])
                          since     (into '[[(<= ?since-t ?completed)]])
                          until     (into '[[(>= ?until-t ?completed)]]))
          in-syms (cond-> ['$]
                    scope     (conj '?scope)
                    agent-id  (conj '?agent)
                    since     (conj '?since-t)
                    until     (conj '?until-t))
          q (vec (concat [:find '[(pull ?e [*]) ...] :in] in-syms [:where] where-clauses))
          args (cond-> []
                 scope     (conj scope)
                 agent-id  (conj agent-id)
                 since     (conj since)
                 until     (conj until))
          results (apply da-query q args)]
      (->> results
           (sort-by :done-task/completed-at #(compare %2 %1))
           (take limit)
           vec))
    (catch Exception e
      (log/warn "Failed to query done tasks:" (.getMessage e))
      [])))

(defn recent-completions
  "Query recently completed tasks. Convenience for 'what did we do last week?'

   Arguments:
     opts - Optional map:
       :scope   - Project scope filter
       :days    - How many days back (default: 7)
       :limit   - Max results (default: 50)

   Returns:
     Vector of task entity maps, most recent first."
  [& [opts]]
  (let [{:keys [scope days limit] :or {days 7 limit 50}} opts
        since (Date. (- (System/currentTimeMillis) (* days 24 60 60 1000)))]
    (query-done-tasks {:scope scope :since since :limit limit})))

;; =============================================================================
;; Task Edge Operations (norm 002)
;; =============================================================================

(defn archive-task-edge!
  "Create an edge between two done tasks.

   Arguments:
     edge-data - Map with:
       :from       - Source done-task ID (required)
       :to         - Target done-task ID (required)
       :relation   - Keyword from schema/task-edge-relations (required)
       :created-by - Agent/system that created this edge
       :confidence - Confidence score 0.0-1.0 (default: 1.0)

   Returns:
     {:created true :edge-id <id>} or {:created false :error <msg>}"
  [edge-data]
  (try
    (let [{:keys [from to relation created-by confidence]
           :or   {confidence 1.0}} edge-data]
      (when-not (and from to relation)
        (throw (ex-info "from, to, and relation are required"
                        {:edge-data edge-data})))
      (when-not (schema/valid-task-edge-relation? relation)
        (throw (ex-info (str "Invalid relation: " relation
                             ". Valid: " schema/task-edge-relations)
                        {:relation relation})))
      (let [edge-id (str (UUID/randomUUID))
            tx-data (cond-> {:task-edge/id edge-id
                             :task-edge/from from
                             :task-edge/to to
                             :task-edge/relation relation
                             :task-edge/created-at (Date.)
                             :task-edge/confidence (double confidence)}
                      created-by (assoc :task-edge/created-by created-by))]
        (transact! [tx-data])
        {:created true :edge-id edge-id}))
    (catch Exception e
      (log/warn "Failed to create task edge:" (.getMessage e))
      {:created false :error (.getMessage e)})))

;; =============================================================================
;; Milestone Operations (norm 003)
;; =============================================================================

(defn create-milestone!
  "Create a milestone in the done-archive.

   Arguments:
     milestone-data - Map with:
       :name        - Milestone name (required)
       :scope       - Project scope (required)
       :description - Optional description
       :target-date - Optional target date (java.util.Date)
       :status      - Status keyword :active, :completed, :cancelled (default: :active)

   Returns:
     {:created true :milestone-id <id>} on success"
  [milestone-data]
  (try
    (let [{:keys [name scope description target-date status]} milestone-data
          ms-id (str (UUID/randomUUID))
          now (Date.)
          tx-data (cond-> {:milestone/id ms-id
                           :milestone/name name
                           :milestone/scope scope
                           :milestone/created-at now
                           :milestone/status (or status :active)}
                    description (assoc :milestone/description description)
                    target-date (assoc :milestone/target-date target-date))]
      (transact! [tx-data])
      {:created true :milestone-id ms-id})
    (catch Exception e
      (log/warn "Failed to create milestone:" (.getMessage e))
      {:created false :error (.getMessage e)})))

(defn link-task-to-milestone!
  "Link a done-task to a milestone.

   Arguments:
     milestone-id - Milestone ID
     task-id      - Done-task ID

   Returns:
     {:linked true} on success"
  [milestone-id task-id]
  (try
    (transact! [{:milestone/id milestone-id
                 :milestone/task-ids task-id}])
    {:linked true}
    (catch Exception e
      (log/warn "Failed to link task to milestone:" (.getMessage e))
      {:linked false :error (.getMessage e)})))

(defn milestone-progress
  "Get completion progress for a milestone.

   Arguments:
     milestone-id - Milestone ID

   Returns:
     {:milestone-id <id> :name <name> :status <status>
      :task-count <n> :tasks [...task summaries...]}"
  [milestone-id]
  (try
    (let [ms (first (da-query '[:find [(pull ?e [*]) ...]
                                :in $ ?ms-id
                                :where
                                [?e :milestone/id ?ms-id]]
                              milestone-id))]
      (if ms
        (let [task-ids (:milestone/task-ids ms #{})
              tasks (when (seq task-ids)
                      (da-query '[:find [(pull ?e [:done-task/id :done-task/title
                                                   :done-task/completed-at]) ...]
                                  :in $ [?tid ...]
                                  :where
                                  [?e :done-task/id ?tid]]
                                (vec task-ids)))]
          {:milestone-id milestone-id
           :name (:milestone/name ms)
           :status (:milestone/status ms)
           :task-count (count (or tasks []))
           :tasks (vec (or tasks []))})
        {:milestone-id milestone-id
         :name nil
         :status nil
         :task-count 0
         :tasks []}))
    (catch Exception e
      (log/warn "Failed to get milestone progress:" (.getMessage e))
      {:milestone-id milestone-id :name nil :status nil :task-count 0 :tasks []})))

;; =============================================================================
;; Utility
;; =============================================================================

(defn task-count
  "Count total archived tasks, optionally filtered by scope."
  [& [opts]]
  (try
    (let [{:keys [scope]} opts]
      (if scope
        (count (da-query '[:find ?e
                           :in $ ?scope
                           :where
                           [?e :done-task/scope ?scope]]
                         scope))
        (count (da-query '[:find ?e
                           :where
                           [?e :done-task/id]]))))
    (catch Exception e
      (log/warn "Failed to count tasks:" (.getMessage e))
      0)))

(defn healthy?
  "Check if the done-archive DB is healthy (connectable)."
  []
  (rescue false
    (ensure-conn!)
    true))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private DateValue
  [:fn {:gen/schema [:int {:min 0 :max 4102444800000}]
        :gen/fmap #(Date. (long %))
        :error/message "should be a java.util.Date"}
   #(instance? Date %)])

(def InstLike
  "What ->inst accepts: a Date, an Instant, an ISO-8601 string, or anything
   else (which yields nil)."
  [:any {:gen/schema [:or DateValue :string
                      [:enum "2026-01-01T00:00:00Z" "2026-02-10T12:34:56+00:00"
                       "2026-02-10T12:34:56.123+0000" "2026-02-10T12:34:56Z[UTC]"]
                      :int :nil]}])

(def ^:private Opts [:maybe :map])

(def ^:private Conn
  "An open store connection: a derefable handle whose deref is the current
   db value. Store-agnostic on purpose (no store-internal predicate), so the
   contract does not couple to a concrete store. No generator: a contract
   check calls the zero-arity conn fns, it never needs to fabricate one."
  [:fn {:error/message "should be a derefable store connection"}
   #(instance? clojure.lang.IDeref %)])

;; ensure-conn! answers the open connection or throws (create/connect failure);
;; it never answers nil, so a connection is the whole value domain.
(m/=> ensure-conn! [:=> [:cat] Conn])
(m/=> reset-conn! [:=> [:cat] Conn])
(m/=> reset-schema-state! [:=> [:cat] Conn])

(m/=> db-path [:=> [:cat] :string])
(m/=> ->inst [:=> [:cat InstLike] [:maybe DateValue]])
(m/=> close! [:=> [:cat] :nil])
(m/=> archive-done-task!
      [:function
       [:=> [:cat :map] [:or [:map [:archived [:= true]] [:task-id :string]]
                         [:map [:archived [:= false]] [:error [:maybe :string]]]]]
       [:=> [:cat :map Opts] [:or [:map [:archived [:= true]] [:task-id :string]]
                              [:map [:archived [:= false]] [:error [:maybe :string]]]]]])
;; delete-database! takes any confirm value: the docstring defines the
;; behaviour for every one (anything but :i-mean-it throws the guarded
;; ex-info), so the guard, not the contract, rejects a wrong confirm.
(m/=> delete-database! [:=> [:cat :any] :nil])
(m/=> query-done-tasks [:function [:=> [:cat] [:vector :map]] [:=> [:cat Opts] [:vector :map]]])
(m/=> recent-completions [:function [:=> [:cat] [:vector :map]] [:=> [:cat Opts] [:vector :map]]])
(m/=> archive-task-edge! [:=> [:cat :map]
                          [:or [:map [:created [:= true]] [:edge-id :string]]
                           [:map [:created [:= false]] [:error [:maybe :string]]]]])
(m/=> create-milestone! [:=> [:cat :map]
                         [:or [:map [:created [:= true]] [:milestone-id :string]]
                          [:map [:created [:= false]] [:error [:maybe :string]]]]])
(m/=> link-task-to-milestone! [:=> [:cat :any :any]
                               [:or [:map [:linked [:= true]]]
                                [:map [:linked [:= false]] [:error [:maybe :string]]]]])
(m/=> milestone-progress [:=> [:cat :any]
                          [:map [:milestone-id :any] [:name :any] [:status :any]
                           [:task-count nat-int?] [:tasks [:vector :map]]]])
(m/=> task-count [:function [:=> [:cat] nat-int?] [:=> [:cat Opts] nat-int?]])
(m/=> healthy? [:=> [:cat] :boolean])