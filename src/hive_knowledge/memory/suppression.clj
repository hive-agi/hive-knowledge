;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.memory.suppression
  "Negative-edge suppression — the CORRECTNESS boundary for memory retrieval.

   ## The rule

   An entry that a newer entry `:supersedes` is WRONG. Wrongness is not a
   ranking preference, so suppression is applied at the EXIT of every
   retrieval path and is never gated on a rerank/feature flag. The only
   knob is the per-call `:include-superseded?` audit opt-in.

   ## Why not prune the traversal

   A superseded node is still a legitimate BRIDGE at depth > 1 — pruning it
   inside `mem-window`'s BFS silently loses its far-side neighbors. Expansion
   keeps walking through it; the merge boundary drops it.

   ## :contradicts is NOT :supersedes

   `hive-knowledge.lsp-inference.persist/sync-cycle-violations!` writes
   `:contradicts` edges for NAMESPACE DEPENDENCY CYCLES with
   `:kg-edge/source-type :inferred` and an arbitrary cycle direction. The
   TARGET of such an edge is not \"the wrong memory\". Treating an incoming
   `:contradicts` as suppression would silently delete every cycle-violation
   note from search. So:
     - `:supersedes`  → suppress, always, on by default.
     - `:contradicts` → suppress ONLY under `:strict-contradictions?` AND only
       for edges whose provenance is a truth reconciler (source-type ≠
       `:inferred`). Off by default until the provenance of the existing
       `:contradicts` edges is audited.

   ## DIP

   Pure over `IKGMem`. Reads nothing from config, no env vars. The batched
   fast-path resolves `hive-mcp.knowledge-graph.edges/batch-get-edges-to`
   lazily and only for the production adapter (or when no store is
   registered at all) — the in-memory test double is never bypassed."
  (:require [hive-dsl.result :refer [rescue]]
            [hive-knowledge.memory.kgmem :as kgmem]
            [hive-dsl.resolve :refer [try-resolve]]))

(def negative-relations
  "KG relations whose TARGET is the losing side of the edge."
  #{:supersedes :contradicts})

(def ^:private datahike-adapter-class
  "Class name of the production IKGMem adapter. Compared by name so this ns
   never requires kgmem-datahike (which would drag hive-mcp onto the
   classpath of test JVMs that wire only the in-memory double)."
  "hive_knowledge.memory.kgmem_datahike.DatahikeKGMem")

;; =============================================================================
;; Incoming-edge lookup (batched where it matters)
;; =============================================================================

(defn- kg-edge->in
  "Project a raw Datahike edge entity into the IKGMem-shaped incoming map,
   PLUS `:source-type` — the provenance field IKGMem does not expose and the
   `:contradicts` gate needs."
  [e]
  {:from        (:kg-edge/from e)
   :relation    (:kg-edge/relation e)
   :source-type (:kg-edge/source-type e)})

(defn- batch-incoming-via-kg
  "One KG query for all ids. Returns {id [edge-map ...]} or nil when the
   hive-mcp KG namespaces are not resolvable (test JVM, no-KG deploy)."
  [ids]
  (when-let [f (try-resolve 'hive-mcp.knowledge-graph.edges/batch-get-edges-to)]
    (rescue nil
      (reduce-kv (fn [acc id edges] (assoc acc id (mapv kg-edge->in edges)))
                 {}
                 (f (vec ids))))))

(defn- per-id-incoming
  [store ids]
  (into {} (map (fn [id] [id (vec (kgmem/mem-edges-to store id nil))])) ids))

(defn incoming-edges
  "Map of {id → seq-of-incoming-edges} for `ids`.

   Batched via the KG when `store` is the production Datahike adapter (whose
   per-id `mem-edges-to` is one Datalog query each — an N+1 inside a 15s
   interceptor budget) or when there is no store at all. Otherwise walks the
   IKGMem protocol per id, which is O(1) on the in-memory double."
  [store ids]
  (let [ids (vec (distinct (remove nil? ids)))]
    (cond
      (empty? ids) {}

      (nil? store)
      (or (batch-incoming-via-kg ids) {})

      (= datahike-adapter-class (.getName (class store)))
      (or (batch-incoming-via-kg ids) (per-id-incoming store ids))

      :else (per-id-incoming store ids))))

;; =============================================================================
;; Predicates over an id's incoming edges
;; =============================================================================

(defn- edges-superseded?
  "Edge direction is load-bearing: newer --:supersedes--> older, so the
   superseded node is the TARGET."
  [edges]
  (boolean (some #(= :supersedes (:relation %)) edges)))

(defn- reconciler-contradiction?
  "An incoming :contradicts edge that came from a truth reconciler rather than
   the LSP ns-dependency-cycle writer (`:source-type :inferred`)."
  [edge]
  (and (= :contradicts (:relation edge))
       (not= :inferred (:source-type edge))))

(defn- edges-contradicted? [edges]
  (boolean (some reconciler-contradiction? edges)))

(defn- edges-suppressed?
  [edges {:keys [strict-contradictions?]}]
  (or (edges-superseded? edges)
      (and strict-contradictions? (edges-contradicted? edges))))

;; =============================================================================
;; Public surface
;; =============================================================================

(defn superseded?
  "True when some node holds a :supersedes edge INTO `id`."
  [store id]
  (edges-superseded? (get (incoming-edges store [id]) id)))

(defn contradicted?
  "True when some truth-reconciler node holds a :contradicts edge INTO `id`.
   Cycle-violation edges (:source-type :inferred) never count."
  [store id]
  (edges-contradicted? (get (incoming-edges store [id]) id)))

(defn suppressed?
  "True when `id` must not be returned by search.
   opts: {:strict-contradictions? bool} — default false, see ns docstring."
  ([store id] (suppressed? store id nil))
  ([store id opts]
   (edges-suppressed? (get (incoming-edges store [id]) id) opts)))

(defn suppressed-ids
  "Set of the ids in `ids` that must not be returned. ONE batched edge lookup.
   Total — returns #{} rather than throwing, so suppression can never take
   down a retrieval path it is only meant to narrow.

   opts:
     :include-superseded?    — audit opt-in; when true nothing is suppressed
     :strict-contradictions? — also drop reconciler-contradicted ids"
  ([store ids] (suppressed-ids store ids nil))
  ([store ids opts]
   (if (or (empty? ids) (:include-superseded? opts))
     #{}
     (rescue #{}
       (let [edge-map (incoming-edges store ids)]
         (into #{}
               (filter #(edges-suppressed? (get edge-map %) opts))
               (distinct ids)))))))

(defn suppress-ids
  "Remove suppressed ids, preserving order. Total — on any failure the input
   passes through unchanged."
  ([store ids] (suppress-ids store ids nil))
  ([store ids opts]
   (let [bad (suppressed-ids store ids opts)]
     (if (empty? bad)
       (vec ids)
       (into [] (remove bad) ids)))))

(defn suppress-entries
  "Remove suppressed entries from a coll of entry maps carrying `:id`.
   One batched edge lookup for the whole coll. Order preserved."
  ([store entries] (suppress-entries store entries nil))
  ([store entries opts]
   (let [bad (suppressed-ids store (keep :id entries) opts)]
     (if (empty? bad)
       (vec entries)
       (into [] (remove #(bad (:id %))) entries)))))
