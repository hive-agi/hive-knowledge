;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.proximum-store
  "Proximum-backed vector search for done-archive tasks.

   Provides HNSW-based semantic search over archived done tasks,
   native to the Datahike/replikativ ecosystem. Eliminates the
   Chroma HTTP round-trip for done-task search.

   Dual-write architecture:
   - Datahike: Datalog queries (structured: by scope, agent, timerange, milestone)
   - Proximum: Semantic search ('find tasks related to KG refactoring')

   Success criteria (from an earlier design decision):
   - Search quality >= Chroma (manual 20-query comparison)
   - Latency < 10ms (vs Chroma 50-200ms HTTP)
   - No data loss, protocol-clean

   SOLID-S: Single Responsibility — vector search for done-archive only.
   SOLID-O: Open for extension — can index other entities later.
   CLARITY-A: Experimental — graceful degradation when Proximum unavailable."
  (:require [taoensso.timbre :as log]
            [clojure.string]
            [malli.core :as m]
            [hive-knowledge.vector.schema :as vs]
            [hive-knowledge.vector.embed-gate :as embed-gate]
            [hive-knowledge.host.embedding :as host-embedding]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:private default-dim
  "Embedding dimension. Matches Ollama default (nomic-embed-text)."
  384)

(def ^:private default-capacity
  "Maximum number of vectors in the HNSW index."
  50000)

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private store-state
  (atom {:index nil
         :initialized? false
         :indexed-count 0}))

;; =============================================================================
;; Lazy Initialization
;; =============================================================================

(defn- resolve-proximum
  "Lazily resolve proximum.core namespace. Returns map of resolved fns or nil."
  []
  (try
    (require 'proximum.core)
    {:create-index (resolve 'proximum.core/create-index)
     :search (resolve 'proximum.core/search)}
    (catch Exception e
      (log/debug "Proximum not available:" (.getMessage e))
      nil)))

(defn- ensure-index!
  "Ensure the HNSW index is initialized. Idempotent."
  []
  (when-not (:initialized? @store-state)
    (if-let [{:keys [create-index]} (resolve-proximum)]
      (try
        (let [idx (create-index {:type :hnsw
                                 :dim default-dim
                                 :store-config {:backend :memory
                                                :id (java.util.UUID/randomUUID)}
                                 :capacity default-capacity})]
          (swap! store-state assoc :index idx :initialized? true)
          (log/info "Proximum HNSW index initialized" {:dim default-dim :capacity default-capacity}))
        (catch Exception e
          (log/warn "Failed to initialize Proximum index:" (.getMessage e))))
      (log/debug "Proximum not on classpath — vector search unavailable")))
  (:index @store-state))

;; =============================================================================
;; Embedding
;; =============================================================================

(defn- get-embedding
  "Get embedding vector for text via the host's configured provider.
   Returns float-array, or nil when no provider is configured."
  [text]
  (some-> (host-embedding/embed-text text) float-array))

(defn- task-to-text
  "Convert task data to searchable text string."
  [{:keys [title scope agent-id milestone files]}]
  (str (or title "")
       (when scope (str " [" scope "]"))
       (when agent-id (str " agent:" agent-id))
       (when milestone (str " milestone:" milestone))
       (when (seq files) (str " files:" (clojure.string/join "," files)))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn index-done-task!
  "Index a completed task for semantic search.

   Arguments:
     task-data - Map with at minimum :id and :title

   Returns:
     {:indexed true} on success, {:indexed false :reason <msg>} on failure"
  [task-data]
  (try
    (if-let [idx (ensure-index!)]
      (let [text (task-to-text task-data)
            embedding (get-embedding text)]
        (if embedding
          (let [new-idx (assoc idx (:id task-data) embedding)]
            (swap! store-state assoc :index new-idx)
            (swap! store-state update :indexed-count inc)
            (log/debug "Indexed done task:" (:id task-data))
            {:indexed true})
          {:indexed false :reason "embedding-failed"}))
      {:indexed false :reason "proximum-unavailable"})
    (catch Exception e
      (log/debug "Failed to index done task:" (.getMessage e))
      {:indexed false :reason (.getMessage e)})))

(def ^:private DoneTask
  "What index-done-task! reads. done-archive passes the caller's raw task
   data, so even :id may be absent (the archive mints one on its side)."
  [:map
   [:id {:optional true} [:maybe :string]]
   [:title {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:agent-id {:optional true} [:maybe :string]]
   [:milestone {:optional true} [:maybe :string]]
   [:files {:optional true} [:maybe [:or [:sequential :string] [:set :string]]]]])

(m/=> index-done-task! [:=> [:cat DoneTask] vs/IndexResult])

(defn search-done-tasks
  "Semantic search over indexed done tasks.

   Arguments:
     query-text - Natural language search query
     opts       - Optional map:
       :k      - Number of results (default: 10)

   Returns:
     Vector of {:id <task-id> :distance <float>} sorted by relevance,
     or empty vector if search unavailable."
  [query-text & [opts]]
  (try
    (let [{:keys [k] :or {k 10}} opts]
      (if-let [idx (:index @store-state)]
        (if-let [query-vec (get-embedding query-text)]
          (if-let [{:keys [search]} (resolve-proximum)]
            (let [results (search idx query-vec k)]
              (vec results))
            [])
          (do (log/debug "Search embedding failed for query")
              []))
        []))
    (catch Exception e
      (log/debug "Proximum search failed:" (.getMessage e))
      [])))

(m/=> search-done-tasks [:=> [:cat :string [:? [:maybe [:map [:k {:optional true} :int]]]]] [:vector vs/DistanceHit]])

(defn reindex-from-datahike!
  "Rebuild the Proximum index from all done-archive tasks in Datahike.

   Embeds run in broker-admitted chunks (hive-knowledge.vector.embed-gate).

   Arguments:
     scope - Optional scope filter
     opts  - optional {:broker :chunk-size :timeout-ms :query-fn :embed-fn}

   Returns:
     {:reindexed <count>}, or the broker error Result
     (:broker/heap-critical | :budget/timeout ...) with :reindexed counting
     tasks indexed before the rejection. Never retried here."
  [& [scope opts]]
  (try
    (when-let [query-fn (or (:query-fn opts)
                            (requiring-resolve 'hive-knowledge.done-archive/query-done-tasks))]
      (if (ensure-index!)
        (let [tasks (map (fn [task]
                           {:id (:done-task/id task)
                            :title (:done-task/title task)
                            :scope (:done-task/scope task)
                            :agent-id (:done-task/agent-id task)
                            :files (vec (:done-task/files task))})
                         (query-fn (cond-> {:limit 10000}
                                     scope (assoc :scope scope))))
              res (embed-gate/index-chunked!
                   tasks
                   (merge (select-keys opts [:broker :chunk-size :timeout-ms])
                          {:dim default-dim
                           :->text task-to-text
                           :embed-fn (or (:embed-fn opts) get-embedding)
                           :index! (fn [task emb]
                                     (swap! store-state
                                            (fn [s] (-> s
                                                        (update :index assoc (:id task) emb)
                                                        (update :indexed-count inc))))
                                     true)}))]
          (if (contains? res :ok)
            (let [n (get-in res [:ok :indexed])]
              (log/info "Reindexed" n "tasks from Datahike")
              {:reindexed n})
            (-> res (dissoc :indexed) (assoc :reindexed (:indexed res)))))
        {:reindexed 0 :error "proximum-unavailable"}))
    (catch Exception e
      (log/warn "Reindex from Datahike failed:" (.getMessage e))
      {:reindexed 0 :error (.getMessage e)})))

(m/=> reindex-from-datahike! [:=> [:cat [:? [:maybe :string]] [:? [:maybe :map]]] [:maybe vs/ReindexResult]])

(defn stats
  "Get current Proximum store statistics."
  []
  (let [state @store-state]
    {:initialized? (:initialized? state)
     :indexed-count (:indexed-count state)
     :dim default-dim
     :capacity default-capacity}))

(m/=> stats [:=> [:cat] vs/IndexStats])
