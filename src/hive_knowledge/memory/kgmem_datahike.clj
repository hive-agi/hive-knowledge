;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.kgmem-datahike
  "Production IKGMem adapter — wraps the live hive-mcp KG/memory stores.

   Implements `hive-knowledge.memory.kgmem/IKGMem` by delegating to:
     - `hive-mcp.knowledge-graph.edges.queries` for kg-edge lookups
     - `hive-knowledge.vector.metadata-store/find-by-tags` for tag → ids
     - `hive-mcp.protocols.memory/get-store` + `get-entry` for meta lookups

   ## DIP discipline

   This file is the ONLY place hive-knowledge.memory.* code touches the
   concrete Datahike-backed stores. logic-search/relations/smart-search
   stages depend on IKGMem — this adapter is the seam where the abstraction
   meets a concrete backend. Swap this for `kgmem-milvus` or `kgmem-graphql`
   without touching the goal vocabulary.

   ## Lazy resolution

   `try-resolve` is used so this ns can load in environments where the
   hive-mcp KG namespaces aren't on the classpath (e.g. unit-test JVMs
   that wire only the in-memory adapter). Each method falls back to a
   safe empty value if its underlying fn isn't resolvable."
  (:require [hive-knowledge.memory.kgmem :as kgmem]
            [hive-knowledge.graph.edge-tiers :as et]
            [taoensso.timbre :as log]
            [clojure.set]
            [hive-knowledge.memory.kgmem-batch :as kb]
            [hive-dsl.resolve :refer [try-resolve]]))

(defn- try-call
  "Resolve `sym` and apply with `args`. Returns `fallback` on any failure."
  [sym fallback & args]
  (if-let [f (try-resolve sym)]
    (try
      (apply f args)
      (catch Exception e
        (log/debug "kgmem-datahike: call failed" sym (ex-message e))
        fallback))
    fallback))

;; =============================================================================
;; Edge → IKGMem-shaped map
;; =============================================================================

;; `:source-type` is projected alongside `:relation` because provenance is what
;; the tier gate reads. It is OPTIONAL in the KG schema (write.clj does not
;; require it), so legacy edges carry nil — edge-tiers then falls back to the
;; relation keyword alone. Never drop it here: dropping it is exactly the bug.

(defn- edge->out
  "Project a Datahike edge entity to {:to id :relation kw :source-type kw}."
  [edge]
  {:to          (:kg-edge/to edge)
   :relation    (:kg-edge/relation edge)
   :source-type (:kg-edge/source-type edge)})

(defn- edge->in
  "Project a Datahike edge entity to {:from id :relation kw :source-type kw}."
  [edge]
  {:from        (:kg-edge/from edge)
   :relation    (:kg-edge/relation edge)
   :source-type (:kg-edge/source-type edge)})

;; =============================================================================
;; Adapter record
;; =============================================================================

(defrecord DatahikeKGMem []
  kgmem/IKGMem

  (mem-tags-of [_ id]
    ;; Memory entries store tags on the entry itself, not as a separate
    ;; index. find-by-tags is the inverse direction; for forward lookup
    ;; we pull the entry and read its :tags. Falls back to #{} on miss.
    (let [entry (try-call 'hive-mcp.vectordb.facade/get-entry-by-id nil id)]
      (set (or (:tags entry) []))))

  (mem-edges-from [_ id relation]
    (let [edges (try-call 'hive-mcp.knowledge-graph.edges.queries/get-edges-from
                          [] id)]
      (cond->> (map edge->out edges)
        relation (filter #(= relation (:relation %))))))

  (mem-edges-to [_ id relation]
    (let [edges (try-call 'hive-mcp.knowledge-graph.edges.queries/get-edges-to
                          [] id)]
      (cond->> (map edge->in edges)
        relation (filter #(= relation (:relation %))))))

  (mem-meta [_ id]
    (when-let [entry (try-call 'hive-mcp.vectordb.facade/get-entry-by-id nil id)]
      {:type    (:type entry)
       :scope   (:project-id entry)
       :created (:created entry)}))

  (mem-window [this seed-ids depth]
    (kgmem/mem-window this seed-ids depth nil))

  (mem-window [this seed-ids depth {:keys [tiers]}]
    ;; Bounded BFS over structural edges. Cap depth at 3 to keep
    ;; hydration cheap even on dense subgraphs. Only edges in `tiers` are
    ;; walked — the statistical tier (:co-accessed, :projects-to, :relates) is
    ;; ~76% of the live KG and does not expand unless the caller asks.
    (let [d     (min (or depth 1) 3)
          tiers (or tiers et/default-expansion-tiers)]
      (loop [frontier (set seed-ids)
             seen     (set seed-ids)
             remaining d]
        (if (or (zero? remaining) (empty? frontier))
          seen
          (let [next-ids (into #{}
                               (mapcat
                                (fn [id]
                                  (concat
                                    (->> (kgmem/mem-edges-from this id nil)
                                         (filter #(et/expansion-edge? % tiers))
                                         (map :to))
                                    (->> (kgmem/mem-edges-to this id nil)
                                         (filter #(et/expansion-edge? % tiers))
                                         (map :from)))))
                               frontier)
                novel    (clojure.set/difference next-ids seen)]
            (recur novel
                   (clojure.set/union seen novel)
                   (dec remaining))))))))

;; Batch capability: the logic-search window is hydrated in ONE vector-store
;; round-trip (facade/get-entries-by-ids -> IMemoryStoreBatch get-entries)
;; instead of one get-entry-by-id per candidate id. Each per-id call was a
;; milvus-clj `future` on the unbounded send-off pool (MEM-LOGIC-SEARCH-POOL-BOUND).
;; When the active store's circuit breaker is open, nothing is called at all.

(defn- store-circuit-open?
  "True when the active vector store reports its breaker open. Soft-resolved:
   absent breaker ns (non-Milvus backend, test JVM) reads as closed."
  []
  (boolean (try-call 'hive-milvus.circuit/open? false)))

(defn- batch-get-entries
  "One batched read for `ids`. Throws on store failure so `kb/hydrate` reports
   it as :batch-read-failed (try-call would swallow it into an empty answer)."
  [ids]
  (if-let [f (try-resolve 'hive-mcp.vectordb.facade/get-entries-by-ids)]
    (or (f (vec ids)) [])
    (throw (ex-info "get-entries-by-ids not resolvable" {:ids (count ids)}))))

(extend-type DatahikeKGMem
  kb/IKGMemBatch
  (mem-prefetch [this ids]
    (kb/hydrate this ids {:circuit-open? store-circuit-open?
                          :get-entries   batch-get-entries})))

(defn create
  "Build a DatahikeKGMem instance. Idempotent — no per-instance state."
  []
  (->DatahikeKGMem))

(defn install!
  "Install a DatahikeKGMem as the default *kgmem* used by logic-search.
   Called from addon init; safe to call multiple times."
  []
  (kgmem/set-default! (create)))
