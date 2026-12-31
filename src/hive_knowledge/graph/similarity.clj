;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.similarity
  "Structural similarity between KG entries based on relationship patterns.

   Computes similarity between entries by comparing their *graph topology*
   rather than content/embeddings. This implements the S(t) term from the
   Structural-Behavioral Dominance axiom:

     ∂promotion/∂t = α·S(t) + β·B(t) + γ·M(t)·δ(literal)
     where α >> β > γ

   Similarity measures:
   - **Relation Signature**: Multiset of (relation, direction) pairs for a node
   - **Neighbor Overlap**: Jaccard index of shared neighbor sets
   - **Edge-Type Jaccard**: Jaccard over relation-type sets (ignoring neighbors)
   - **Combined Score**: Weighted combination of the above

   L3+ Algorithms:
   - **classify-abstraction-level**: Three-tier classification (type → keyword → graph-position)
   - **extract-knowledge-gaps**: Graph topology gap detection (dangling refs, missing edges, stale chains)

   SOLID-S: Single Responsibility - structural similarity only.
   SOLID-O: Open for extension via new similarity metrics.
   CLARITY-A: Performance bounded - queries are O(edges) per node."
  (:require [hive-knowledge.host.kg :as edges]
            [clojure.set :as set]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.bounded-atom :as ba]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]))

;; =============================================================================
;; Relation Signature Extraction
;; =============================================================================

(defn- signature-from-edges
  "Build a relation signature from a node's already-fetched outgoing and
   incoming edge seqs. Shared by `relation-signature` (single-node fetch)
   and the bulk index builder so both produce byte-identical signatures."
  [outgoing incoming]
  {:outgoing-types (frequencies (map :kg-edge/relation outgoing))
   :incoming-types (frequencies (map :kg-edge/relation incoming))
   :outgoing-neighbors (set (map :kg-edge/to outgoing))
   :incoming-neighbors (set (map :kg-edge/from incoming))
   :degree (+ (count outgoing) (count incoming))})

(defn relation-signature
  "Extract the relation signature of a node: a multiset of [relation direction] pairs.

   The signature captures the *shape* of a node's connections without
   depending on the specific neighbor IDs. Two nodes with identical
   signatures play the same structural role in the graph.

   Arguments:
     node-id - The memory entry ID

   Returns:
     {:outgoing-types  {<relation-kw> <count>}   ;; e.g. {:implements 2, :depends-on 1}
      :incoming-types  {<relation-kw> <count>}   ;; e.g. {:refines 1}
      :outgoing-neighbors #{<node-ids>}           ;; who this node points to
      :incoming-neighbors #{<node-ids>}           ;; who points to this node
      :degree           <total-edge-count>}

   Example:
     (relation-signature \"20260131-abc\")
     => {:outgoing-types {:implements 2, :depends-on 1}
         :incoming-types {:refines 1, :co-accessed 3}
         :outgoing-neighbors #{\"entry-a\" \"entry-b\" \"entry-c\"}
         :incoming-neighbors #{\"entry-d\" \"entry-e\" \"entry-f\" \"entry-g\"}
         :degree 7}"
  [node-id]
  {:pre [(string? node-id)]}
  (signature-from-edges (edges/get-edges-from node-id)
                        (edges/get-edges-to node-id)))

(m/=> relation-signature [:=> [:cat :string] [:map [:outgoing-types [:map-of :keyword :int]] [:incoming-types [:map-of :keyword :int]] [:outgoing-neighbors [:set :string]] [:incoming-neighbors [:set :string]] [:degree :int]]])

;; =============================================================================
;; Similarity Metrics
;; =============================================================================

(defn- jaccard-index
  "Compute Jaccard similarity coefficient between two sets.
   J(A,B) = |A ∩ B| / |A ∪ B|
   Returns 0.0 if both sets are empty, 1.0 if both are equal."
  [set-a set-b]
  (if (and (empty? set-a) (empty? set-b))
    1.0  ;; Two empty sets are perfectly similar (vacuous truth)
    (let [intersection-size (count (set/intersection set-a set-b))
          union-size (count (set/union set-a set-b))]
      (if (zero? union-size)
        0.0
        (double (/ intersection-size union-size))))))

(defn- multiset-jaccard
  "Compute generalized Jaccard similarity for multisets (frequency maps).
   J_gen(A,B) = Σ min(A_i, B_i) / Σ max(A_i, B_i)
   Returns 1.0 if both are empty."
  [freq-a freq-b]
  (if (and (empty? freq-a) (empty? freq-b))
    1.0
    (let [all-keys (set/union (set (keys freq-a)) (set (keys freq-b)))
          sum-min (reduce + 0 (map (fn [k]
                                     (min (get freq-a k 0)
                                          (get freq-b k 0)))
                                   all-keys))
          sum-max (reduce + 0 (map (fn [k]
                                     (max (get freq-a k 0)
                                          (get freq-b k 0)))
                                   all-keys))]
      (if (zero? sum-max)
        0.0
        (double (/ sum-min sum-max))))))

(defn neighbor-overlap
  "Compute neighbor overlap between two nodes using Jaccard index.
   Considers both outgoing and incoming neighbors.

   Arguments:
     sig-a - Relation signature of node A (from `relation-signature`)
     sig-b - Relation signature of node B

   Returns:
     {:outgoing <jaccard-of-outgoing-neighbors>
      :incoming <jaccard-of-incoming-neighbors>
      :combined <average-of-both>}"
  [sig-a sig-b]
  (let [out-j (jaccard-index (:outgoing-neighbors sig-a)
                             (:outgoing-neighbors sig-b))
        in-j (jaccard-index (:incoming-neighbors sig-a)
                            (:incoming-neighbors sig-b))
        combined (/ (+ out-j in-j) 2.0)]
    {:outgoing out-j
     :incoming in-j
     :combined combined}))

(m/=> neighbor-overlap [:=> [:cat :map :map] [:map [:outgoing :double] [:incoming :double] [:combined :double]]])

(defn edge-type-similarity
  "Compute similarity between two nodes based on their edge type distributions.
   Uses multiset Jaccard over relation-type frequency maps.

   Arguments:
     sig-a - Relation signature of node A
     sig-b - Relation signature of node B

   Returns:
     {:outgoing <multiset-jaccard-of-outgoing-types>
      :incoming <multiset-jaccard-of-incoming-types>
      :combined <average-of-both>}"
  [sig-a sig-b]
  (let [out-j (multiset-jaccard (:outgoing-types sig-a)
                                (:outgoing-types sig-b))
        in-j (multiset-jaccard (:incoming-types sig-a)
                               (:incoming-types sig-b))
        combined (/ (+ out-j in-j) 2.0)]
    {:outgoing out-j
     :incoming in-j
     :combined combined}))

(m/=> edge-type-similarity [:=> [:cat :map :map] [:map [:outgoing :double] [:incoming :double] [:combined :double]]])

(defn structural-similarity
  "Compute combined structural similarity between two nodes.

   Combines three signals:
   1. Edge-type similarity (relation distribution match) - weight: 0.5
   2. Neighbor overlap (shared connections) - weight: 0.3
   3. Degree similarity (similar connectivity level) - weight: 0.2

   Arguments:
     sig-a - Relation signature of node A
     sig-b - Relation signature of node B
     opts  - Optional map:
             :weights {:edge-type  0.5  ;; how much edge types matter
                       :neighbor   0.3  ;; how much shared neighbors matter
                       :degree     0.2} ;; how much degree similarity matters

   Returns:
     {:score    <0.0-1.0 combined similarity>
      :details  {:edge-type  <0.0-1.0>
                 :neighbor   <0.0-1.0>
                 :degree     <0.0-1.0>}}"
  [sig-a sig-b & [opts]]
  (let [default-weights {:edge-type 0.5
                         :neighbor  0.3
                         :degree    0.2}
        weights (merge default-weights (:weights opts))

        ;; Edge-type similarity
        et-sim (edge-type-similarity sig-a sig-b)
        et-score (:combined et-sim)

        ;; Neighbor overlap
        nb-sim (neighbor-overlap sig-a sig-b)
        nb-score (:combined nb-sim)

        ;; Degree similarity: 1 - |d_a - d_b| / max(d_a, d_b, 1)
        deg-a (:degree sig-a 0)
        deg-b (:degree sig-b 0)
        deg-max (max deg-a deg-b 1)
        deg-score (- 1.0 (/ (double (Math/abs (- deg-a deg-b))) deg-max))

        ;; Weighted combination
        combined (+ (* (:edge-type weights) et-score)
                    (* (:neighbor weights) nb-score)
                    (* (:degree weights) deg-score))]
    {:score combined
     :details {:edge-type et-score
               :neighbor nb-score
               :degree deg-score}}))

(m/=> structural-similarity [:=> [:cat :map :map [:maybe :map]] [:map [:score :double] [:details :map]]])

;; =============================================================================
;; Batch Operations
;; =============================================================================

(defn- collect-all-node-ids
  "Unique node IDs on a bounded unscoped edge read (at most
   `er/default-unscoped-limit` edges), never a whole-graph walk.
   Returns a set of node-id strings."
  []
  (let [all-edges (er/scoped-or-capped nil)]
    (into #{} (concat (map :kg-edge/from all-edges)
                      (map :kg-edge/to all-edges)))))

(defn- collect-node-ids-in-scope
  "Collect all unique node IDs within a scope.
   Returns a set of node-id strings."
  [scope]
  (let [scoped-edges (er/read-edges {:scope scope})]
    (into #{} (concat (map :kg-edge/from scoped-edges)
                      (map :kg-edge/to scoped-edges)))))

(defn build-signature-index
  "Pre-compute relation signatures for all nodes in scope.
   Returns a map of {node-id -> relation-signature}.

   Arguments:
     opts - Optional map:
            :scope     - Limit to nodes within this scope
            :node-ids  - Explicit set of node IDs to index (overrides scope)

   Fast path: signatures are built from TWO bulk edge queries
   (`batch-get-edges-from` + `batch-get-edges-to`) over the whole node set
   rather than 2 lookups per node, so cost is O(2 queries) not O(2N). The
   bulk fetch is intentionally UNSCOPED on edges so a node's signature
   still reflects ALL its edges (identical semantics to
   `relation-signature`); :scope only restricts which nodes are indexed."
  [& [opts]]
  (let [raw-ids (or (:node-ids opts)
                    (if-let [scope (:scope opts)]
                      (collect-node-ids-in-scope scope)
                      (collect-all-node-ids)))
        node-ids (filterv string? raw-ids)
        skipped  (- (count raw-ids) (count node-ids))]
    (when (pos? skipped)
      (log/warn "build-signature-index: skipped" skipped "non-string node IDs"))
    (log/debug "Building signature index for" (count node-ids) "nodes")
    (if (empty? node-ids)
      {}
      (let [out-map (edges/batch-get-edges-from node-ids)
            in-map  (edges/batch-get-edges-to node-ids)]
        (persistent!
         (reduce (fn [acc nid]
                   (assoc! acc nid (signature-from-edges (get out-map nid)
                                                         (get in-map nid))))
                 (transient {})
                 node-ids))))))

(defonce ^:private signature-index-cache
  ;; {cache-key -> {:token <edge-count> :index {node-id -> signature}}}
  (doto (ba/bounded-atom {:max-entries 32
                          :ttl-ms (* 30 60 1000)
                          :eviction-policy :lru
                          :name "signature-index-cache"})
    (ba/register-sweepable! :similarity/signature-index-cache)))

(defn- index-version-token
  "Cheap O(1) revision token derived from the in-memory edge-stats cache.
   Changes when edges are added/removed in the relevant scope, which is the
   only mutation that can alter a signature index. Scoped builds key off the
   scope's edge count; global/node-id builds off the total."
  [scope]
  (rescue 0
    (let [stats (edges/edge-stats)]
      (if scope
        (get-in stats [:by-scope scope] 0)
        (:total-edges stats 0)))))

(defn- index-cache-key
  "Stable cache key for a build-signature-index opts map."
  [opts]
  (cond
    (:node-ids opts) [:node-ids (hash (set (:node-ids opts)))]
    (:scope opts)    [:scope (:scope opts)]
    :else            [:all]))

(def dirty-rebuild-threshold
  "Above this many dirty node ids an incremental re-sign costs about as much
   as a full rebuild, so the global index is rebuilt instead."
  500)

(defonce ^:private dirty-state
  ;; Edge writes observed since the cached GLOBAL index was built:
  ;; :nodes - endpoint ids whose signature may have changed
  ;; :net   - observed adds minus observed removes (checked against the
  ;;          edge-count token delta to detect unobserved writes)
  (atom {:nodes #{} :net 0}))

(def edge-write-events
  "Events whose payload carries the written edge's :from / :to endpoints."
  {:kg/edge-added 1 :kg/edge-created 1 :kg/edge-removed -1})

(defn record-edge-write
  "Pure: fold one observed edge write into a dirty-state map."
  [state event-id {:keys [from to]}]
  (if-let [delta (edge-write-events event-id)]
    (-> state
        (update :nodes into (filter string?) [from to])
        (update :net + delta))
    state))

(m/=> record-edge-write [:=> [:cat :map :keyword :map] :map])

(defn- on-edge-write!
  [context]
  (let [[event-id payload] (some-> context :coeffects :event)]
    (swap! dirty-state record-edge-write event-id payload)))

(defonce ^:private edge-write-observer
  (rescue nil
    (when-let [reg (requiring-resolve 'hive.events.observer/register-observer!)]
      (let [mk (requiring-resolve 'hive.events.observer/on-events)]
        (reg (mk ::signature-dirty-tracker (keys edge-write-events) on-edge-write!))))))

(defn refresh-signature-index
  "Pure planner + applier for the global signature index.

   cached - {:token t :index {...}} or nil
   dirty  - {:nodes #{...} :net n}, writes observed since `cached` was built
   token  - current edge-count token
   build  - (fn [opts]) -> {node-id signature}, `build-signature-index`

   Returns {:mode :hit|:incremental|:full :index ...}. Incremental re-signs
   only the dirty nodes, and only when the observed net edge delta equals
   the token delta (otherwise some write went unobserved and a full rebuild
   is the only sound answer) and the dirty set is at most
   `dirty-rebuild-threshold`. A re-signed node left with no edges is
   dropped, as a full rebuild (which indexes edge endpoints) would."
  [{:keys [cached dirty token force? build]}]
  (let [{:keys [nodes net]} dirty]
    (cond
      (and (not force?) cached (= token (:token cached)))
      {:mode :hit :index (:index cached)}

      (and (not force?)
           cached
           (seq nodes)
           (<= (count nodes) dirty-rebuild-threshold)
           (= (- token (:token cached)) net))
      (let [fresh (build {:node-ids nodes})]
        {:mode :incremental
         :index (reduce (fn [idx nid]
                          (let [sig (get fresh nid)]
                            (if (and sig (pos? (:degree sig 0)))
                              (assoc idx nid sig)
                              (dissoc idx nid))))
                        (:index cached)
                        nodes)})

      :else
      {:mode :full :index (build {})})))

(m/=> refresh-signature-index [:=> [:cat :map] [:map [:mode [:enum :hit :incremental :full]] [:index :map]]])

(defn signature-index-cached
  "Cached variant of `build-signature-index`.

   Returns the same {node-id -> relation-signature} map but memoizes per
   cache-key (node-id set / scope / global) and auto-invalidates whenever the
   edge-count version token changes. Callers running repeated similarity
   queries over the same scope should prefer this over rebuilding.

   The GLOBAL index (no :scope / :node-ids) is refreshed incrementally: edge
   writes observed on the event bus mark their endpoints dirty, and on a
   token mismatch only those nodes are re-signed (see
   `refresh-signature-index`). Scoped and node-id indexes rebuild in full.

   opts - same as `build-signature-index` (:scope / :node-ids), plus
          :force? - skip the cache and rebuild unconditionally."
  [& [opts]]
  (let [k (index-cache-key opts)
        token (index-version-token (:scope opts))
        cached (ba/bget signature-index-cache k)]
    (if (= k [:all])
      (if (and (not (:force? opts)) cached (= token (:token cached)))
        (:index cached)
        ;; Take the dirty set and reset it in one step BEFORE reading edges:
        ;; a write landing during the rebuild is then re-signed next time.
        (let [[dirty _] (reset-vals! dirty-state {:nodes #{} :net 0})
              {:keys [mode index]} (refresh-signature-index
                                    {:cached cached :dirty dirty :token token
                                     :force? (:force? opts)
                                     :build #(build-signature-index (not-empty %))})]
          (log/debug "signature-index" mode "refresh;" (count (:nodes dirty)) "dirty nodes")
          (ba/bput! signature-index-cache k {:token token :index index})
          index))
      (if (and (not (:force? opts))
               cached
               (= token (:token cached)))
        (:index cached)
        (let [index (build-signature-index opts)]
          (ba/bput! signature-index-cache k {:token token :index index})
          index)))))

(defn invalidate-signature-index-cache!
  "Drop the cached signature indexes. Safe to call after bulk edge mutations;
   normal add/remove is already detected via the version token."
  []
  (ba/bclear! signature-index-cache))

(defn- neighborhood-node-ids
  "Node ids within `er/default-hops` of `node-id`: the candidate set an
   unscoped similarity query compares against, read by bounded hops."
  [node-id]
  (into #{node-id}
        (comp (mapcat (juxt :kg-edge/from :kg-edge/to)) (filter string?))
        (er/neighborhood-edges [node-id])))

(defn find-structurally-similar
  "Find entries structurally similar to a given entry.

   Arguments:
     node-id   - The reference node to compare against
     opts      - Optional map:
                 :threshold  - Minimum similarity score (default: 0.3)
                 :limit      - Maximum results to return (default: 10)
                 :scope      - Limit search to this scope
                 :index      - Pre-computed signature index (from build-signature-index)
                 :weights    - Custom weights for structural-similarity

   Without :scope or :index the candidates are the nodes within
   `er/default-hops` of `node-id` (bounded hops), not the whole graph.

   Returns:
     Vector of {:node-id <id>
                :score   <0.0-1.0>
                :details {:edge-type <n> :neighbor <n> :degree <n>}}
     sorted by score descending."
  [node-id & [opts]]
  {:pre [(string? node-id)]}
  (let [{:keys [threshold limit scope index weights]
         :or {threshold 0.3
              limit 10}} opts
        ;; Get or build signature index (cached per scope / node set, token-invalidated)
        sig-index (or index
                      (signature-index-cached
                       (if scope
                         {:scope scope}
                         {:node-ids (neighborhood-node-ids node-id)})))
        ref-sig (or (get sig-index node-id)
                    (relation-signature node-id))
        ;; Compare against all other nodes
        candidates (dissoc sig-index node-id)
        sim-opts (when weights {:weights weights})]
    (log/debug "Finding structurally similar to" node-id
               "among" (count candidates) "candidates"
               "threshold:" threshold)
    (->> candidates
         (map (fn [[candidate-id candidate-sig]]
                (let [sim (structural-similarity ref-sig candidate-sig sim-opts)]
                  (assoc sim :node-id candidate-id))))
         (filter #(>= (:score %) threshold))
         (sort-by :score >)
         (take limit)
         vec)))

(defn pairwise-similarity
  "Compute structural similarity between two specific nodes.
   Convenience function for comparing exactly two entries.

   Arguments:
     node-a - First node ID
     node-b - Second node ID
     opts   - Optional weights map

   Returns:
     {:score <0.0-1.0> :details {...}}"
  [node-a node-b & [opts]]
  {:pre [(string? node-a) (string? node-b)]}
  (let [sig-a (relation-signature node-a)
        sig-b (relation-signature node-b)]
    (structural-similarity sig-a sig-b opts)))

;; =============================================================================
;; Cluster Detection (Structural Roles)
;; =============================================================================

(defn find-structural-roles
  "Group nodes by their structural role (relation-type signature).

   Nodes with identical edge-type distributions play the same 'role'
   in the graph. This groups them without needing embedding similarity.

   Arguments:
     opts - Optional map:
            :scope         - Limit to this scope
            :min-group-size - Minimum members for a role (default: 2)
            :ignore-counts  - If true, group by relation type presence only,
                              ignoring edge counts (default: false)

   Returns:
     Vector of {:role-key    <canonical-signature-key>
                :members     [<node-ids>]
                :member-count <n>
                :outgoing-types {<relation> <count>}
                :incoming-types {<relation> <count>}}
     sorted by member-count descending."
  [& [opts]]
  (let [{:keys [scope min-group-size ignore-counts]
         :or {min-group-size 2
              ignore-counts false}} opts
        sig-index (signature-index-cached (when scope {:scope scope}))
        ;; Create role key from signature
        role-key-fn (if ignore-counts
                      ;; Presence-only: just the set of relation types
                      (fn [sig]
                        [(set (keys (:outgoing-types sig)))
                         (set (keys (:incoming-types sig)))])
                      ;; Full: include counts
                      (fn [sig]
                        [(:outgoing-types sig)
                         (:incoming-types sig)]))
        ;; Group nodes by role key
        groups (group-by (fn [[_nid sig]] (role-key-fn sig))
                         sig-index)]
    (log/debug "Found" (count groups) "structural roles")
    (->> groups
         (map (fn [[role-key members]]
                (let [member-ids (map first members)
                      sample-sig (second (first members))]
                  {:role-key role-key
                   :members (vec member-ids)
                   :member-count (count member-ids)
                   :outgoing-types (:outgoing-types sample-sig)
                   :incoming-types (:incoming-types sample-sig)})))
         (filter #(>= (:member-count %) min-group-size))
         (sort-by :member-count >)
         vec)))

;; =============================================================================
;; Similarity Summary (for MCP tool integration)
;; =============================================================================

(defn similarity-report
  "Generate a human-readable similarity report for a node.
   Suitable for returning from MCP tool calls.

   Arguments:
     node-id - The reference node
     opts    - Same as find-structurally-similar options

   Returns:
     {:node-id     <id>
      :signature   {:outgoing-types {...} :incoming-types {...} :degree n}
      :similar     [{:node-id <id> :score <n> :details {...}} ...]
      :roles       [{:role-key ... :members [...]} ...]}"
  [node-id & [opts]]
  {:pre [(string? node-id)]}
  (let [sig (relation-signature node-id)
        similar (find-structurally-similar node-id opts)
        ;; Find roles this node belongs to
        all-roles (find-structural-roles opts)
        my-roles (filter #(some #{node-id} (:members %)) all-roles)]
    {:node-id node-id
     :signature {:outgoing-types (:outgoing-types sig)
                 :incoming-types (:incoming-types sig)
                 :degree (:degree sig)}
     :similar similar
     :roles (vec my-roles)}))

;; =============================================================================
;; L3+ Algorithm: Abstraction Level Classification
;; =============================================================================
;;
;; Three-tier classification (from an earlier design decision):
;;   Tier 1 — Type-based default (in kg-schema/derive-abstraction-level)
;;   Tier 2 — Content-keyword bump (in tools.memory.classify)
;;   Tier 3 — Structural graph position (HERE — L3+ insight via kg traverse)

(def ^:private l4-content-patterns
  "Content patterns indicating L4 (intent) abstraction."
  [#"(?i)\b(must\s+always|must\s+never|inviolable)\b"
   #"(?i)\baxiom:"
   #"(?i)\bprinciple:"
   #"(?i)\bADR:"
   #"(?i)\bdecision:"])

(def ^:private l3-content-patterns
  "Content patterns indicating L3 (pattern) abstraction."
  [#"(?i)\bpattern:"
   #"(?i)\bconvention:"
   #"(?i)\b(always\s+do|when\s+\S+,\s+do)\b"
   #"(?i)\bidiom\b"])

(def ^:private l1-content-patterns
  "Content patterns indicating L1 (disc) abstraction."
  [#"(?i)\bfile:"
   #"(?i)\bpath:"
   #"(?i)\bgit\s+commit\b"
   #"(?i)\bhash:"
   #"(?i)\bline\s+\d+"
   #"(?i)\bat\s+line\b"])

(defn- content-keyword-level
  "Tier 2: Content keyword bump. Returns 1-4 or nil."
  [content]
  (when (and content (not (str/blank? (str content))))
    (let [s (str content)]
      (cond
        (some #(re-find % s) l4-content-patterns) 4
        (some #(re-find % s) l3-content-patterns) 3
        (some #(re-find % s) l1-content-patterns) 1
        :else nil))))

(defn- graph-position-level
  "Tier 3: Classify based on structural graph position.
   Uses the node's relation signature to infer abstraction level.

   - Many incoming :implements → L4 (intent that others implement)
   - Many incoming :derived-from → L3 (pattern others derive from)
   - Only :co-accessed edges → L2 (semantic, no structural significance)
   - Leaf node with no edges → L1 (ephemeral)

   Returns 1-4 or nil."
  [node-id]
  (try
    (let [sig (relation-signature node-id)
          in-types (:incoming-types sig)
          out-types (:outgoing-types sig)
          degree (:degree sig)
          implements-in (get in-types :implements 0)
          refines-in (get in-types :refines 0)
          derived-in (get in-types :derived-from 0)
          co-accessed-in (get in-types :co-accessed 0)
          co-accessed-out (get out-types :co-accessed 0)
          total-co (+ co-accessed-in co-accessed-out)
          structural-edges (- degree total-co)]
      (cond
        ;; Zero edges — ephemeral leaf
        (zero? degree) 1
        ;; High incoming :implements count — intent node (L4)
        (>= implements-in 2) 4
        ;; Has incoming :implements or outgoing :depends-on from many → L4
        (and (pos? implements-in) (pos? (get out-types :depends-on 0))) 4
        ;; High incoming :derived-from or :refines — pattern node (L3)
        (>= (+ derived-in refines-in) 2) 3
        ;; Any structural edges but not heavily referenced — L2
        (pos? structural-edges) nil ;; don't override, let other tiers decide
        ;; Only co-accessed — semantic (L2)
        (and (pos? total-co) (zero? structural-edges)) 2
        :else nil))
    (catch Exception e
      (log/debug "Graph position classification failed for" node-id (.getMessage e))
      nil)))

(defn classify-abstraction-level
  "Three-tier abstraction level classification for a memory entry.

   Called by hive-mcp classify.clj via :gs/classify extension point.
   Adds Tier 3 (graph-position) analysis on top of the heuristic level.

   Arguments:
     entry-type      - String type of the memory entry (e.g. \"decision\")
     content         - Content text of the entry
     tags            - Vector of tag strings
     heuristic-level - Level already computed by Tier 1+2 (integer 1-4)

   Returns:
     Integer 1-4 if graph analysis provides stronger signal than heuristic,
     or nil to fall back to heuristic-level."
  [_entry-type content _tags heuristic-level]
  (rescue nil
    (let [kw-level (content-keyword-level content)
              ;; Tier 3: Graph position (requires a node ID — derive from content)
              ;; We use entry-type to decide if graph analysis is worth attempting.
              ;; Graph position only adds signal when the entry has a known ID.
              ;; In practice this is called with content that may contain the entry ID.
              ;; For now, graph-position is used when entry has KG edges already.
              ;; The heuristic-level from hive-mcp is already type+content+tag merged.
              ;; We only override when our keyword or graph signal is STRONGER.
              final-level (cond
                            ;; Explicit keyword signal overrides
                            (and kw-level (> kw-level (or heuristic-level 2))) kw-level
                            (and kw-level (< kw-level (or heuristic-level 2))) kw-level
                            ;; Default: don't override the caller's heuristic
                            :else nil)]
          final-level)))

(defn classify-with-graph-position
  "Full three-tier classification including graph-position analysis.
   Use when you have a known node-id to query the graph.

   Arguments:
     node-id         - Memory entry ID (for graph traversal)
     entry-type      - String type
     content         - Content text
     heuristic-level - Level from Tier 1+2

   Returns:
     Integer 1-4 — best available classification."
  [node-id _entry-type content heuristic-level]
  (let [graph-level (graph-position-level node-id)
        kw-level (content-keyword-level content)]
    (or graph-level kw-level heuristic-level 2)))

;; =============================================================================
;; Applied-Knowledge Scoring
;; =============================================================================

(def ^:private file-path-patterns
  "Regex patterns indicating codebase-applied knowledge."
  [#"(?i)\bsrc/"
   #"\.[a-z]{2,4}\b"           ;; file extensions (.clj, .py, .ts, etc.)
   #"(?i)\bnamespace/"
   #"[a-z][a-z0-9_-]*\.[a-z][a-z0-9_-]*/"  ;; dotted namespace paths
   #"(?i)\bdefn\s"
   #"(?i)\bdef\s"])

(defn applied-knowledge-score
  "Score how 'applied' vs 'extracted' an entry is.
   Applied entries reference codebase files, namespaces, or have
   :applies-to KG edges. Returns 0.0-1.0."
  [node-id content]
  (let [;; Check for file path patterns in content (0.0-0.5)
        content-str (str content)
        path-signal (if (some #(re-find % content-str) file-path-patterns)
                      0.5
                      0.0)
        ;; Check for :applies-to outgoing KG edges (0.0-0.5)
        kg-signal (rescue 0.0
                    (let [sig (relation-signature node-id)
                                              applies-to (get-in sig [:outgoing-types :applies-to] 0)]
                                          (if (pos? applies-to) 0.5 0.0)))]
    (min 1.0 (+ path-signal kg-signal))))

;; =============================================================================
;; L3+ Algorithm: Knowledge Gap Detection (Graph Topology)
;; =============================================================================
;;
;; Detects structural gaps in the knowledge graph:
;; 1. Dangling references: Content mentions IDs that don't exist
;; 2. Missing reverse edges: A :implements B but B has no :depends-on A
;; 3. Isolated high-L nodes: L4 with zero outgoing :implements/:refines
;; 4. Stale chains: :depends-on to expired/deleted entries

(def ^:private memory-id-pattern
  "Regex to match memory entry IDs in content (format: 14-digit timestamp + hex)."
  #"\b(\d{14}-[0-9a-f]{8})\b")

(defn- find-referenced-ids
  "Extract memory entry IDs referenced in content text."
  [content]
  (when content
    (->> (re-seq memory-id-pattern (str content))
         (map second)
         distinct
         vec)))

(defn- detect-dangling-references
  "Find content references to memory IDs that have no KG edges.
   These are 'dangling refs' — the content mentions entries not in the graph."
  [content]
  (let [ref-ids (find-referenced-ids content)]
    (->> ref-ids
         (filter (fn [id]
                   (let [sig (relation-signature id)]
                     (zero? (:degree sig)))))
         (mapv (fn [id]
                 {:gap-type :dangling-reference
                  :node-id id
                  :description (str "Referenced ID " id " has no KG edges")
                  :severity :medium})))))

(defn- detect-missing-reverse-edges
  "Find cases where A :implements B but B has no :depends-on A.
   Indicates incomplete edge bidirectionality."
  [& [scope]]
  (let [all-edges (er/scoped-or-capped scope)]
    (->> all-edges
         (filter #(= :implements (:kg-edge/relation %)))
         (keep (fn [edge]
                 (let [from (:kg-edge/from edge)
                       to (:kg-edge/to edge)
                       reverse-edge (edges/find-edge to from :depends-on)]
                   (when-not reverse-edge
                     {:gap-type :missing-reverse-edge
                      :node-id to
                      :description (str "Node " to " is implemented by " from
                                        " but has no :depends-on reverse edge")
                      :severity :low}))))
         vec)))

(defn- detect-isolated-high-l-nodes
  "Find L4 axiom/decision nodes with zero outgoing structural edges.
   Intent without execution — the decision exists but nothing implements it."
  [& [scope]]
  (let [node-ids (if scope
                   (collect-node-ids-in-scope scope)
                   (collect-all-node-ids))]
    (->> node-ids
         (keep (fn [nid]
                 (let [sig (relation-signature nid)
                       in-types (:incoming-types sig)
                       out-types (:outgoing-types sig)
                       implements-in (get in-types :implements 0)
                       ;; Node looks like L4 if it has incoming :implements
                       ;; or if its outgoing types include :depends-on (pattern of axioms)
                       looks-l4? (or (>= implements-in 2)
                                     (and (pos? implements-in)
                                          (pos? (get out-types :depends-on 0))))
                       ;; Check if it has any outgoing structural edges
                       has-outgoing-structural? (some (fn [[rel cnt]]
                                                        (and (pos? cnt)
                                                             (not= rel :co-accessed)))
                                                      out-types)]
                   (when (and looks-l4? (not has-outgoing-structural?))
                     {:gap-type :isolated-intent
                      :node-id nid
                      :description (str "High-L node " nid " has " implements-in
                                        " incoming :implements but no outgoing structural edges")
                      :severity :high}))))
         vec)))

(defn- detect-stale-chains
  "Find nodes with :depends-on edges pointing to entries that have no edges.
   These are dead references — the dependency target was likely deleted or expired."
  [& [scope]]
  (let [all-edges (er/scoped-or-capped scope)]
    (->> all-edges
         (filter #(= :depends-on (:kg-edge/relation %)))
         (keep (fn [edge]
                 (let [target (:kg-edge/to edge)
                       target-sig (relation-signature target)]
                   ;; If the target has zero degree, it's a dead node
                   ;; (only this edge pointing TO it would give it degree > 0,
                   ;; but we check if target has its own outgoing edges)
                   (when (and (zero? (count (:outgoing-types target-sig)))
                              (<= (:degree target-sig) 1))
                     {:gap-type :stale-chain
                      :node-id (:kg-edge/from edge)
                      :description (str "Node " (:kg-edge/from edge) " depends on "
                                        target " which appears dead (no outgoing edges)")
                      :severity :medium}))))
         vec)))

(defn extract-knowledge-gaps
  "Detect structural knowledge gaps via graph topology analysis.

   Called by hive-mcp gaps.clj via :gs/detect-gaps extension point.
   Augments content-based gap detection with graph-structural gaps.

   Arguments:
     content   - Content text of the entry
     all-gaps  - Vector of gap strings already detected by Tier 1 (regex)

   Returns:
     Augmented vector of gap strings including graph-structural gaps,
     or nil to fall back to the content-based gaps."
  [content all-gaps]
  (rescue nil
    (let [;; Detect dangling references from content
              dangling (detect-dangling-references content)
              ;; Convert structural gaps to gap strings matching existing format
              structural-gap-strings (mapv (fn [{:keys [gap-type description severity]}]
                                             (str (name gap-type) " [" (name severity) "]: "
                                                  description))
                                           dangling)]
          (if (seq structural-gap-strings)
            (vec (distinct (concat all-gaps structural-gap-strings)))
            nil))))

(defn detect-all-knowledge-gaps
  "Full graph topology gap analysis. Use for comprehensive gap detection
   beyond single-entry content analysis.

   Arguments:
     opts - Optional map:
            :scope   - Limit analysis to this scope
            :limit   - Maximum gaps to return (default: 50)

   Returns:
     Vector of {:gap-type keyword
                :node-id  string
                :description string
                :severity :high|:medium|:low}"
  [& [opts]]
  (let [{:keys [scope limit] :or {limit 50}} opts
        dangling-from-graph (detect-missing-reverse-edges scope)
        isolated (detect-isolated-high-l-nodes scope)
        stale (detect-stale-chains scope)
        all-gaps (concat isolated stale dangling-from-graph)]
    (->> all-gaps
         (sort-by (fn [{:keys [severity]}]
                    (case severity :high 0 :medium 1 :low 2 3)))
         (take limit)
         vec)))