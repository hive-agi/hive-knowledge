;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.persist
  "Side-effect functions for persisting LSP inferences to hive-mcp KG/memory.

   Uses requiring-resolve to bridge to hive-mcp (same pattern as lsp-mcp.kg-bridge).
   All functions are bang-suffixed (!) to indicate side effects."
  (:require [taoensso.timbre :as log]
            [clojure.string]
            [hive-knowledge.host.degrade :as degrade]
            [malli.core :as m]))

;; =============================================================================
;; Symbol Resolution (lazy — no compile-time coupling)
;; =============================================================================

(defn- resolve-fn
  "Resolve a symbol via requiring-resolve. Returns the var's fn or nil."
  [sym]
  (try
    (requiring-resolve sym)
    (catch Exception e
      (log/debug "Failed to resolve:" sym (ex-message e))
      nil)))

;; =============================================================================
;; Memory Entry Bridge
;; =============================================================================

(defn- add-memory-entry!
  "Add a memory entry via the vectordb facade (provider-agnostic — routes
   to Chroma, Milvus, Qdrant per the :default slot). Returns entry-id
   string or nil on failure."
  [entry project-id]
  (when-let [index-fn (resolve-fn 'hive-mcp.vectordb.facade/index-memory-entry!)]
    (try
      (let [inject-fn (resolve-fn 'hive-mcp.tools.memory.scope/inject-project-scope)
            tags      (cond-> (vec (:tags entry))
                        inject-fn (inject-fn project-id))
            hash-fn   (resolve-fn 'hive-mcp.vectordb.facade/content-hash)
            c-hash    (when hash-fn (hash-fn (:content entry)))
            dup-fn    (resolve-fn 'hive-mcp.vectordb.facade/find-duplicate)
            existing  (when (and dup-fn c-hash)
                        (dup-fn (:type entry) c-hash :project-id project-id))]
        (if existing
          (do (log/debug "Duplicate entry, reusing:" (:id existing))
              (:id existing))
          (index-fn (cond-> {:type       (:type entry)
                             :content    (:content entry)
                             :tags       tags
                             :duration   (:duration entry)
                             :project-id project-id}
                      c-hash (assoc :content-hash c-hash)))))
      (catch Exception e
        (log/error "Failed to add memory entry:" (ex-message e))
        nil))))

(defn- search-entries
  "The `limit` memory entries semantically nearest to `query`, through
   hive-mcp.vectordb.facade/search-similar. Answers [] when the facade is
   absent or the search failed, and that miss is counted."
  [query {:keys [limit] :or {limit 1}}]
  (if-let [search-fn (resolve-fn 'hive-mcp.vectordb.facade/search-similar)]
    (try
      (vec (search-fn query :limit limit))
      (catch Exception e
        (degrade/record! :memory/search-failed {:message (ex-message e)})
        []))
    (do (degrade/record! :memory/facade) [])))

;; =============================================================================
;; KG Edge Bridge
;; =============================================================================

(defn- add-kg-edge!
  "Add a KG edge to hive-mcp via requiring-resolve.
   Returns edge-id string or nil on failure."
  [edge-map scope]
  (when-let [edge-fn (resolve-fn 'hive-mcp.knowledge-graph.edges/add-edge!)]
    (try
      (edge-fn {:from        (:from edge-map)
                :to          (:to edge-map)
                :relation    (:relation edge-map)
                :scope       scope
                :confidence  (get edge-map :confidence 1.0)
                :source-type (get edge-map :source-type :automated)
                :created-by  (get edge-map :created-by "hive-knowledge")})
      (catch Exception e
        (log/error "Failed to add KG edge:" (ex-message e))
        nil))))

;; =============================================================================
;; Protocol Graph Sync
;; =============================================================================

(defn sync-protocol-graph!
  "Persist protocol implementation graph to KG.

   Creates :implements edges for protocol→impl relationships.
   Also creates a summary memory note.

   Input:  proto-graph from graph/protocol-implementation-graph
           project-id  string
   Output: {:edges-created N :note-id str :errors [str]}"
  [proto-graph project-id]
  (let [{:keys [protocols edges]} proto-graph
        scope     project-id
        errors    (volatile! [])
        ;; Create summary note
        note-id   (when (seq protocols)
                    (add-memory-entry!
                     {:type     "note"
                      :content  (str "Protocol implementation graph: "
                                     (count protocols) " protocols, "
                                     (count edges) " implementation edges.\n"
                                     "Protocols: " (mapv :name protocols))
                      :tags     ["lsp-inference" "protocol-graph"]
                      :duration "medium"}
                     project-id))
        ;; For protocol edges, we need the memory entries to exist first.
        ;; Since edges reference ns:X/Y keys, we need to look up existing entries.
        ;; If they don't exist, we skip (lsp-mcp sync should have created them).
        edge-count (reduce
                    (fn [cnt edge]
                      ;; Try to find existing memory entries for from/to keys
                      (let [from-id (-> (search-entries (:from-key edge) {:limit 1}) first :id)
                            to-id   (-> (search-entries (:to-key edge) {:limit 1}) first :id)]
                        (if (and from-id to-id)
                          (if (add-kg-edge! (assoc edge :from from-id :to to-id) scope)
                            (inc cnt)
                            (do (vswap! errors conj
                                        (str "Failed edge: " (:from-key edge)
                                             " -> " (:to-key edge)))
                                cnt))
                          (do (log/debug "Skipping edge — entries not found:"
                                         (:from-key edge) "->" (:to-key edge))
                              cnt))))
                    0
                    edges)]
    {:edges-created edge-count
     :note-id      note-id
     :errors       @errors}))

;; =============================================================================
;; Fan Metrics Sync
;; =============================================================================

(defn sync-fan-metrics!
  "Persist fan-in/fan-out classification as memory notes.

   Creates notes for hotspots, hubs, and complex functions.

   Input:  classified from graph/classify-fan-metrics
           project-id string
   Output: {:notes-created N :errors [str]}"
  [classified project-id]
  (let [{:keys [hotspots hubs complex]} classified
        errors (volatile! [])
        notes  (volatile! 0)]
    ;; Hotspot notes (high priority — both hub and complex)
    (doseq [{:keys [key fan-in fan-out]} hotspots]
      (when (add-memory-entry!
             {:type     "note"
              :content  (str "HOTSPOT: " key " — fan-in=" fan-in " fan-out=" fan-out
                             ". High coupling AND complexity. Refactoring candidate.")
              :tags     ["lsp-inference" "hotspot" "refactor-candidate"]
              :duration "short"}
             project-id)
        (vswap! notes inc)))
    ;; Hub notes
    (when (seq hubs)
      (when (add-memory-entry!
             {:type     "note"
              :content  (str "Hub functions (fan-in > threshold): "
                             (count hubs) " functions.\n"
                             (mapv :key hubs))
              :tags     ["lsp-inference" "hub"]
              :duration "short"}
             project-id)
        (vswap! notes inc)))
    ;; Complex notes
    (when (seq complex)
      (when (add-memory-entry!
             {:type     "note"
              :content  (str "Complex functions (fan-out > threshold): "
                             (count complex) " functions.\n"
                             (mapv :key complex))
              :tags     ["lsp-inference" "complex"]
              :duration "short"}
             project-id)
        (vswap! notes inc)))
    {:notes-created @notes
     :errors        @errors}))

;; =============================================================================
;; Cycle Violations Sync
;; =============================================================================

(defn sync-cycle-violations!
  "Persist namespace cycle violations as :contradicts KG edges and memory notes.

   Input:  cycle-data from graph/detect-namespace-cycles
           project-id string
   Output: {:edges-created N :notes-created N :errors [str]}"
  [cycle-data project-id]
  (let [{:keys [cycles cycle-edges]} cycle-data
        errors (volatile! [])
        edge-count (volatile! 0)
        note-count (volatile! 0)]
    ;; Create cycle violation notes
    (doseq [cycle cycles]
      (when (add-memory-entry!
             {:type     "note"
              :content  (str "Namespace cycle detected: " (vec (sort (map str cycle)))
                             "\nThese namespaces form a circular dependency.")
              :tags     ["lsp-inference" "cycle-violation"]
              :duration "medium"}
             project-id)
        (vswap! note-count inc)))
    ;; Create :contradicts edges for cyclic dependencies
    (doseq [{:keys [from to]} cycle-edges]
      (let [from-id (-> (search-entries (str "ns:" from) {:limit 1}) first :id)
            to-id   (-> (search-entries (str "ns:" to) {:limit 1}) first :id)]
        (when (and from-id to-id)
          (when (add-kg-edge! {:from        from-id
                               :to          to-id
                               :relation    :contradicts
                               :confidence  0.9
                               :source-type :inferred
                               :created-by  "hive-knowledge"}
                              project-id)
            (vswap! edge-count inc)))))
    {:edges-created @edge-count
     :notes-created @note-count
     :errors        @errors}))

;; =============================================================================
;; Dead Code Sync
;; =============================================================================

(defn sync-dead-code!
  "Persist dead code candidates as memory notes.

   Input:  dead-data from graph/detect-dead-code
           project-id string
   Output: {:notes-created N :errors [str]}"
  [dead-data project-id]
  (let [{:keys [dead-vars dead-count]} dead-data
        errors (volatile! [])]
    (if (pos? dead-count)
      (let [;; Group by namespace for readable notes
            by-ns (group-by :ns dead-vars)
            notes (volatile! 0)]
        (doseq [[ns-sym vars] by-ns]
          (when (add-memory-entry!
                 {:type     "note"
                  :content  (str "Dead code candidates in " ns-sym ": "
                                 (count vars) " unused public vars.\n"
                                 (mapv (fn [v] (str (:name v) " (" (:file v) ":" (:row v) ")"))
                                       vars))
                  :tags     ["lsp-inference" "dead-code" (str "ns:" ns-sym)]
                  :duration "short"}
                 project-id)
            (vswap! notes inc)))
        {:notes-created @notes
         :errors        @errors})
      {:notes-created 0
       :errors        @errors})))

;; =============================================================================
;; Purity Sync
;; =============================================================================

(defn sync-purity!
  "Persist purity classification as a summary memory note.

   Input:  purity-map from graph/classify-purity
           project-id string
   Output: {:notes-created N :errors [str]}"
  [purity-map project-id]
  (let [errors    (volatile! [])
        pure-fns  (filterv (fn [[_ v]] (= :pure (:purity v))) purity-map)
        impure-fns (filterv (fn [[_ v]] (= :impure (:purity v))) purity-map)]
    (when (seq purity-map)
      (if (add-memory-entry!
           {:type     "note"
            :content  (str "Purity analysis: " (count pure-fns) " pure, "
                           (count impure-fns) " impure functions.\n"
                           "Top impure functions:\n"
                           (->> impure-fns
                                (take 20)
                                (mapv (fn [[k v]] (str "  " k " — " (:reason v))))
                                (clojure.string/join "\n")))
            :tags     ["lsp-inference" "purity"]
            :duration "medium"}
           project-id)
        {:notes-created 1 :errors @errors}
        {:notes-created 0 :errors (conj @errors "Failed to create purity note")}))))

;; =============================================================================
;; Orchestrated Sync
;; =============================================================================

(defn sync-all!
  "Orchestrate all persistence operations.

   Input:  results map with inference outputs keyed by category:
             {:protocol-graph <proto-graph>
              :fan-metrics    <classified>
              :cycles         <cycle-data>
              :dead-code      <dead-data>
              :purity         <purity-map>}
           project-id string
   Output: {:protocol <result> :fan <result> :cycles <result>
            :dead-code <result> :purity <result>}"
  [results project-id]
  (let [output (transient {})]
    (when-let [pg (:protocol-graph results)]
      (assoc! output :protocol (sync-protocol-graph! pg project-id)))
    (when-let [fm (:fan-metrics results)]
      (assoc! output :fan (sync-fan-metrics! fm project-id)))
    (when-let [cy (:cycles results)]
      (assoc! output :cycles (sync-cycle-violations! cy project-id)))
    (when-let [dc (:dead-code results)]
      (assoc! output :dead-code (sync-dead-code! dc project-id)))
    (when-let [pu (:purity results)]
      (assoc! output :purity (sync-purity! pu project-id)))
    (persistent! output)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; Every sync-* fn writes through requiring-resolve into hive-mcp; when the
;; host namespaces are absent they degrade to zero-count results with no
;; throw. `project-id` may be nil (persist layer passes it straight through
;; to the host, which drops nil-scoped entries).
(def ^:private SyncErrors [:vector :string])

(m/=> sync-protocol-graph!
      [:=> [:cat :map [:maybe :string]]
       [:map
        [:edges-created nat-int?]
        [:note-id      [:maybe :string]]
        [:errors       SyncErrors]]])

(m/=> sync-fan-metrics!
      [:=> [:cat :map [:maybe :string]]
       [:map
        [:notes-created nat-int?]
        [:errors        SyncErrors]]])

(m/=> sync-cycle-violations!
      [:=> [:cat :map [:maybe :string]]
       [:map
        [:edges-created nat-int?]
        [:notes-created nat-int?]
        [:errors        SyncErrors]]])

(m/=> sync-dead-code!
      [:=> [:cat :map [:maybe :string]]
       [:map
        [:notes-created nat-int?]
        [:errors        SyncErrors]]])

(m/=> sync-purity!
      [:=> [:cat :map [:maybe :string]]
       [:maybe [:map
                [:notes-created nat-int?]
                [:errors        SyncErrors]]]])

(m/=> sync-all!
      [:=> [:cat :map [:maybe :string]]
       [:map-of [:enum :protocol :fan :cycles :dead-code :purity] :map]])
