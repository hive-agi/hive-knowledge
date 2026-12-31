;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.vector.code-index
  "Separate Proximum HNSW index for source code entities.

   Indexes function signatures, file outlines, and namespace summaries
   for semantic code search. Mirrors vector/index.clj pattern with
   code-specific embedding text.

   IO boundary: wraps Proximum + Ollama embedding calls.
   Graceful degradation when either dependency is unavailable.

   Registry keys:
     :ci/index-fn  -> index-function!
     :ci/index-file -> index-file!
     :ci/search    -> search-code
     :ci/reindex   -> reindex-project!"
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-shape.fs.source-exts :as ext]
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
  "Maximum number of vectors in the code HNSW index."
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
  "Ensure the code HNSW index is initialized. Idempotent.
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
          (log/info "Code vector index initialized" {:dim default-dim :capacity default-capacity}))
        (catch Exception e
          (log/warn "Failed to initialize code vector index:" (.getMessage e))))
      (log/debug "Proximum not on classpath — code vector index unavailable")))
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

;; =============================================================================
;; Text Crafting (code-specific embedding text)
;; =============================================================================

(defn- function-to-text
  "Craft embedding text for a function entity.
   Format: 'ns/name — docstring. Args: [x y z]'"
  [{:keys [ns-name fn-name docstring arglists]}]
  (str (when ns-name (str ns-name "/"))
       fn-name
       (when docstring (str " — " docstring))
       (when (seq arglists) (str ". Args: " (str/join " " arglists)))))

(defn- file-to-text
  "Craft embedding text for a file entity.
   Format: 'ns — summary. Forms: fn1, fn2, fn3'"
  [{:keys [ns-name file-path form-names summary]}]
  (str (or ns-name file-path)
       (when summary (str " — " summary))
       (when (seq form-names) (str ". Forms: " (str/join ", " (take 20 form-names))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn index-function!
  "Index a function for semantic code search.

   Arguments:
     entry - Map with:
       :fn-name   str (required)
       :ns-name   str (optional)
       :docstring str (optional)
       :arglists  [str] (optional)
       :file      str (optional, file path)
       :line      int (optional)

   Returns:
     {:indexed true} on success, {:indexed false :reason <msg>} on failure

   Registry key: :ci/index-fn"
  [{:keys [fn-name ns-name] :as entry}]
  (try
    (if-let [idx (ensure-index!)]
      (let [text (function-to-text entry)
            embedding (get-embedding text)
            id (str (or ns-name "_") "/" fn-name)]
        (if embedding
          (let [new-idx (assoc idx id embedding)]
            (swap! index-state assoc :index new-idx)
            (swap! index-state update :indexed-count inc)
            (swap! index-state update :id->meta assoc id
                   (select-keys entry [:ns-name :fn-name :file :line :docstring]))
            {:indexed true :id id})
          {:indexed false :reason "embedding-failed"}))
      {:indexed false :reason "proximum-unavailable"})
    (catch Exception e
      (log/debug "Failed to index function:" (.getMessage e))
      {:indexed false :reason (.getMessage e)})))

(def ^:private FunctionEntity
  "What index-function! reads. Only :fn-name is required; the rest shape the
   embedding text and the stored metadata."
  [:map
   [:fn-name [:maybe :string]]
   [:ns-name {:optional true} [:maybe :string]]
   [:docstring {:optional true} [:maybe :string]]
   [:arglists {:optional true} [:maybe [:sequential :string]]]
   [:file {:optional true} [:maybe :string]]
   [:line {:optional true} [:maybe :int]]])

(m/=> index-function! [:=> [:cat FunctionEntity] vs/IndexResult])

(defn index-file!
  "Index a file outline for semantic code search.

   Arguments:
     entry - Map with:
       :file-path  str (required)
       :ns-name    str (optional)
       :form-names [str] (optional)
       :summary    str (optional)

   Returns:
     {:indexed true} on success, {:indexed false :reason <msg>} on failure

   Registry key: :ci/index-file"
  [{:keys [file-path] :as entry}]
  (try
    (if-let [idx (ensure-index!)]
      (let [text (file-to-text entry)
            embedding (get-embedding text)
            id (str "file:" file-path)]
        (if embedding
          (let [new-idx (assoc idx id embedding)]
            (swap! index-state assoc :index new-idx)
            (swap! index-state update :indexed-count inc)
            (swap! index-state update :id->meta assoc id
                   (select-keys entry [:file-path :ns-name :form-names]))
            {:indexed true :id id})
          {:indexed false :reason "embedding-failed"}))
      {:indexed false :reason "proximum-unavailable"})
    (catch Exception e
      (log/debug "Failed to index file:" (.getMessage e))
      {:indexed false :reason (.getMessage e)})))

(def ^:private FileEntity
  "What index-file! reads. Only :file-path is required."
  [:map
   [:file-path :string]
   [:ns-name {:optional true} [:maybe :string]]
   [:form-names {:optional true} [:maybe [:sequential :string]]]
   [:summary {:optional true} [:maybe :string]]])

(m/=> index-file! [:=> [:cat FileEntity] vs/IndexResult])

(defn search-code
  "Semantic search over indexed code entities.

   Arguments:
     query-text - Natural language search query
     k          - Number of results (default: 10)

   Returns:
     [{:id str :score float :meta map} ...] sorted by relevance,
     or empty vector if search unavailable.

   Registry key: :ci/search"
  [query-text & [k]]
  (try
    (let [k (or k 10)]
      (if-let [idx (:index @index-state)]
        (if-let [query-vec (get-embedding query-text)]
          (if-let [{:keys [search]} (resolve-proximum)]
            (let [results (search idx query-vec k)
                  id->meta (:id->meta @index-state)]
              (mapv (fn [r]
                      (let [id (or (:id r) (first r))
                            dist (or (:distance r) (second r) 0.0)]
                        {:id id
                         :score (/ 1.0 (+ 1.0 (double dist)))
                         :meta (get id->meta id {})}))
                    results))
            [])
          (do (log/debug "Code search embedding failed for query")
              []))
        []))
    (catch Exception e
      (log/debug "Code vector search failed:" (.getMessage e))
      [])))

(m/=> search-code [:=> [:cat :string [:? [:maybe :int]]] [:vector vs/CodeHit]])

(defn reindex-project!
  "Rebuild the code index from LSP var-defs + structural outlines.

   Scans .clj files under project-root, extracts outlines via
   structural/core, and indexes each function + file.

   Arguments:
     project-root - Directory path to scan

   Returns:
     {:reindexed-fns int :reindexed-files int}

   Registry key: :ci/reindex"
  [project-root]
  (try
    (let [outline-fn (requiring-resolve 'hive-shape.core/outline)
          files (->> (file-seq (java.io.File. (str project-root)))
                     (filter #(and (.isFile %)
                                   (ext/tracked-source-ext? (.getName %))))
                     (take 500))
          results
          (reduce
           (fn [acc f]
             (try
               (let [path (.getAbsolutePath f)
                     result (outline-fn {:file path})]
                 (if (:error result)
                   acc
                   (let [ns-name (:ns result)
                         forms (:forms result)
                         named-forms (filter :name forms)
                         form-names (mapv :name named-forms)
                         ;; Index file
                         _ (index-file! {:file-path path
                                         :ns-name ns-name
                                         :form-names form-names})
                         ;; Index each named function
                         fn-count
                         (reduce
                          (fn [cnt form]
                            (let [r (index-function!
                                     {:fn-name (:fn-name form (:name form))
                                      :ns-name ns-name
                                      :docstring (:docstring form)
                                      :arglists (mapv str (or (:arglists form) []))
                                      :file path
                                      :line (:start-line form)})]
                              (if (:indexed r) (inc cnt) cnt)))
                          0
                          named-forms)]
                     (-> acc
                         (update :reindexed-fns + fn-count)
                         (update :reindexed-files inc)))))
               (catch Exception e
                 (log/debug "Failed to index" (.getName f) ":" (.getMessage e))
                 acc)))
           {:reindexed-fns 0 :reindexed-files 0}
           files)]
      (log/info "Code index rebuilt:" (:reindexed-fns results) "functions,"
                (:reindexed-files results) "files")
      results)
    (catch Exception e
      (log/warn "Code reindex failed:" (.getMessage e))
      {:reindexed-fns 0 :reindexed-files 0 :error (.getMessage e)})))

(def ^:private ReindexProjectResult
  "Counts of what a project rebuild indexed, plus `:error` when it failed."
  [:map
   [:reindexed-fns [:int {:min 0}]]
   [:reindexed-files [:int {:min 0}]]
   [:error {:optional true} vs/ErrorMessage]])

(m/=> reindex-project! [:=> [:cat [:or :string [:fn {:gen/schema :string :gen/fmap #(java.io.File. %)} #(instance? java.io.File %)]]] ReindexProjectResult])

(defn stats
  "Get current code vector index statistics."
  []
  (let [state @index-state]
    {:initialized? (:initialized? state)
     :indexed-count (:indexed-count state)
     :dim default-dim
     :capacity default-capacity}))

(m/=> stats [:=> [:cat] vs/IndexStats])
