;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.index
  "Unified vector indexing for all memory entries via Proximum HNSW.

   Extends the proximum_store.clj pattern beyond done-archive to index
   ANY memory entry — axioms, decisions, notes, snippets, conventions.
   This enables semantic seeding for the spreading activation algorithm
   in graph.subgraph.

   IO boundary: wraps Proximum + Ollama embedding calls.
   Graceful degradation when either dependency is unavailable.

   Registry keys:
     :va/index   → index-entry!
     :va/reindex → reindex-all!
     :sg/seeds   → search-similar"
  (:require [taoensso.timbre :as log]
            [clojure.string]
            [hive-knowledge.vector.embed-gate :as embed-gate]
            [hive-knowledge.host.embedding :as host-embedding]
            [malli.core :as m]
            [hive-knowledge.vector.schema :as vs]))

;; =============================================================================
;; Configuration
;; =============================================================================

(def ^:private default-dim
  "Embedding dimension. Matches Ollama default (nomic-embed-text)."
  384)

(def ^:private default-capacity
  "Maximum number of vectors in the HNSW index."
  100000)

;; =============================================================================
;; State
;; =============================================================================

(defonce ^:private index-state
  (atom {:index nil
         :initialized? false
         :indexed-count 0
         :id->meta {}}))

;; =============================================================================
;; Lazy Initialization
;; =============================================================================

(defn- resolve-proximum
  "Lazily resolve proximum.core namespace. Returns map of resolved fns or nil."
  []
  (try
    (require 'proximum.core)
    {:create-index (resolve 'proximum.core/create-index)
     :search       (resolve 'proximum.core/search)}
    (catch Exception e
      (log/debug "Proximum not available:" (.getMessage e))
      nil)))

(defn ensure-index!
  "Ensure the HNSW index is initialized. Idempotent.
   Returns the index or nil if unavailable."
  []
  (when-not (:initialized? @index-state)
    (if-let [{:keys [create-index]} (resolve-proximum)]
      (try
        (let [idx (create-index {:type :hnsw
                                 :dim default-dim
                                 :store-config {:backend :memory
                                                :id (java.util.UUID/randomUUID)}
                                 :capacity default-capacity})]
          (swap! index-state assoc :index idx :initialized? true)
          (log/info "Vector index initialized" {:dim default-dim :capacity default-capacity}))
        (catch Exception e
          (log/warn "Failed to initialize vector index:" (.getMessage e))))
      (log/debug "Proximum not on classpath — vector index unavailable")))
  (:index @index-state))

(m/=> ensure-index! [:=> [:cat] vs/IndexHandle])

;; =============================================================================
;; Embedding
;; =============================================================================

(defn- get-embedding
  "Embedding vector for text through the host's embedding provider, or nil
   (counted by hive-knowledge.host.embedding) when there is none."
  [text]
  (some-> (host-embedding/embed-text text) float-array))

(defn- entry-to-text
  "Convert a memory entry map to searchable text.
   Handles various entry formats (axiom, decision, note, etc.)."
  [{:keys [content type tags]}]
  (str (or content "")
       (when type (str " [" (name type) "]"))
       (when (seq tags) (str " #" (clojure.string/join " #" (map name tags))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn- store-embedding!
  "Assoc a computed `embedding` for `entry` into the HNSW index."
  [idx {:keys [id] :as entry} embedding]
  (swap! index-state assoc :index (assoc idx id embedding))
  (swap! index-state update :indexed-count inc)
  (swap! index-state update :id->meta assoc id (select-keys entry [:type :tags :scope]))
  (log/debug "Indexed entry:" id)
  {:indexed true})

(defn index-entry!
  "Index a memory entry for semantic search.

   Arguments:
     entry - Map with at minimum :id and :content
             Optional: :type, :tags, :scope

   Returns:
     {:indexed true} on success, {:indexed false :reason <msg>} on failure

   Registry key: :va/index"
  [entry]
  (try
    (if-let [idx (ensure-index!)]
      (if-let [embedding (get-embedding (entry-to-text entry))]
        (store-embedding! idx entry embedding)
        {:indexed false :reason "embedding-failed"})
      {:indexed false :reason "proximum-unavailable"})
    (catch Exception e
      (log/debug "Failed to index entry:" (.getMessage e))
      {:indexed false :reason (.getMessage e)})))

(def ^:private MemoryEntry
  "What index-entry! reads: the id, and the content, type and tags that make
   its embedding text. Open: callers pass whole memory entries."
  [:map
   [:id :string]
   [:content {:optional true} [:maybe :string]]
   [:type {:optional true} [:maybe [:or :keyword :string]]]
   [:tags {:optional true} [:maybe [:or [:sequential [:or :string :keyword]]
                                        [:set [:or :string :keyword]]]]]])

(m/=> index-entry! [:=> [:cat MemoryEntry] vs/IndexResult])

(defn search-similar
  "Semantic search over indexed memory entries.

   Arguments:
     query-text - Natural language search query
     k          - Number of results (default: 10)

   Returns:
     [{:id <entry-id> :score <float>} ...] sorted by relevance,
     or empty vector if search unavailable.

   Registry key: :sg/seeds"
  [query-text & [k]]
  (try
    (let [k (or k 10)]
      (if-let [idx (:index @index-state)]
        (if-let [query-vec (get-embedding query-text)]
          (if-let [{:keys [search]} (resolve-proximum)]
            (let [results (search idx query-vec k)]
              ;; Normalize: proximum returns [{:id :distance}]
              ;; Convert distance to score (1 / (1 + distance))
              (mapv (fn [r]
                      (let [id (or (:id r) (first r))
                            dist (or (:distance r) (second r) 0.0)]
                        {:id id
                         :score (/ 1.0 (+ 1.0 (double dist)))}))
                    results))
            [])
          (do (log/debug "Search embedding failed for query")
              []))
        []))
    (catch Exception e
      (log/debug "Vector search failed:" (.getMessage e))
      [])))

(m/=> search-similar [:=> [:cat :string [:? [:maybe :int]]] [:vector vs/ScoredHit]])

(defn reindex-all!
  "Rebuild the vector index from all entries in datahike/chroma.

   Embeds run in broker-admitted chunks (hive-knowledge.vector.embed-gate).

   Arguments:
     conn - ignored (kept for registry arity)
     opts - optional {:broker :chunk-size :timeout-ms :query-fn :embed-fn}

   Returns:
     {:reindexed <count>}, or the broker error Result
     ({:error :broker/heap-critical | :budget/timeout ...}) with :reindexed
     counting entries indexed before the rejection. Never retried here.

   Registry key: :va/reindex"
  [& [_conn opts]]
  (try
    (when-let [query-fn (or (:query-fn opts)
                            (requiring-resolve 'hive-mcp.vectordb.facade/query-entries))]
      (if (ensure-index!)
        (let [entries (map (fn [entry]
                             {:id (:id entry)
                              :content (or (:content entry) "")
                              :type (keyword (or (:type entry) "note"))
                              :tags (vec (:tags entry))
                              :scope (:scope entry)})
                           (query-fn :limit 10000 :include-expired? false))
              res (embed-gate/index-chunked!
                   entries
                   (merge (select-keys opts [:broker :chunk-size :timeout-ms])
                          {:dim default-dim
                           :->text entry-to-text
                           :embed-fn (or (:embed-fn opts) get-embedding)
                           :index! (fn [entry emb]
                                     (:indexed (store-embedding! (:index @index-state) entry emb)))}))]
          (if (contains? res :ok)
            (let [n (get-in res [:ok :indexed])]
              (log/info "Reindexed" n "entries into vector index")
              {:reindexed n})
            (-> res (dissoc :indexed) (assoc :reindexed (:indexed res)))))
        {:reindexed 0 :error "proximum-unavailable"}))
    (catch Exception e
      (log/warn "Reindex failed:" (.getMessage e))
      {:reindexed 0 :error (.getMessage e)})))

(m/=> reindex-all! [:=> [:cat [:? :any] [:? [:maybe :map]]] [:maybe vs/ReindexResult]])

(defn stats
  "Get current vector index statistics."
  []
  (let [state @index-state]
    {:initialized? (:initialized? state)
     :indexed-count (:indexed-count state)
     :dim default-dim
     :capacity default-capacity}))

(m/=> stats [:=> [:cat] vs/IndexStats])
