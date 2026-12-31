;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.activation
  "Spreading activation on knowledge graphs — pure calculation, zero IO.

   Implements a Personalized PageRank variant:
   - Seeds: nodes with initial activation (typically from vector search)
   - Propagation: activation spreads through weighted edges with damping
   - Threshold: prune nodes below minimum activation
   - Max-operator for incoming edges (prevents runaway amplification)

   ACD: Pure Calculation layer — no datahike, no proximum, no side effects.

   Registry keys: :sg/activate (activate), :sg/threshold (threshold-subgraph)")

;; =============================================================================
;; Relation Weights
;; =============================================================================

(def ^:const relation-weights
  "Edge weights by KG relation type.
   Higher weight = stronger semantic connection = more activation flow.

   Relations MISSING from this table fall through to `default-weight` (0.3),
   which is the documented contract for the open `:relates` predicate — but it
   silently over-weighted two machine relations that were simply never listed:

     :projects-to  681k synthetic→raw projections, was propagating at 0.3,
                   i.e. 1.5x HARDER than :co-accessed (0.2). It is the same
                   statistical tier — weight it accordingly.
     :supersedes   hand-authored, was propagating at 0.3, i.e. LESS than the
                   machine-generated :depends-on (0.7). A supersession is the
                   strongest curated link there is.

   Keep every statistical-tier relation (graph.edge-tiers) at or below 0.2."
  {:implements   1.0
   :supersedes   0.9
   :refines      0.8
   :depends-on   0.7
   :derived-from 0.5
   :applies-to   0.4
   :contradicts  0.3
   :co-accessed  0.2
   :projects-to  0.1})

(def ^:const default-weight
  "Fallback weight for unknown relation types — including the open `:relates`
   predicate, whose 0.3 default is contractual (hive-mcp schema.clj)."
  0.3)

(defn relation-weight
  "Look up the propagation weight for a relation type.
   Returns a float in [0.0, 1.0]."
  [relation-type]
  (get relation-weights (keyword relation-type) default-weight))

;; =============================================================================
;; Default Algorithm Parameters
;; =============================================================================

(def ^:const default-opts
  {:damping        0.85   ; decay per hop
   :max-iterations 20     ; convergence limit
   :min-activation 0.1    ; pruning threshold
   :max-nodes      50     ; hard cap on result size
   :convergence    1e-6}) ; early stop when max delta < this

;; =============================================================================
;; Edge Normalization (Pure)
;; =============================================================================

(defn edge-endpoints
  "Extract [from to] from an edge map, handling both plain and namespaced keys."
  [edge]
  [(or (:from edge) (:kg-edge/from edge))
   (or (:to edge) (:kg-edge/to edge))])

(defn edge-relation
  "Extract relation keyword from an edge map, defaulting to :unknown."
  [edge]
  (or (:relation edge) (:kg-edge/relation edge) :unknown))

(defn edge-confidence
  "Extract confidence from an edge map, defaulting to 0.5."
  [edge]
  (or (:confidence edge) (:kg-edge/confidence edge) 0.5))

;; =============================================================================
;; Weighted Adjacency Building (Pure)
;; =============================================================================

(defn build-weighted-adjacency
  "Transform a collection of edge maps into a weighted adjacency structure.

   Input:  [{:from id :to id :relation kw :confidence float} ...]
   Output: {node-id [{:target id :weight float :relation kw} ...]}

   Weight = relation-weight * confidence.
   Edges are bidirectional (undirected propagation)."
  [edges]
  (reduce
   (fn [adj edge]
     (let [[from to] (edge-endpoints edge)
           rel  (edge-relation edge)
           conf (edge-confidence edge)
           w    (* (relation-weight rel) (double conf))]
       (-> adj
           (update from (fnil conj []) {:target to :weight w :relation rel})
           (update to (fnil conj []) {:target from :weight w :relation rel}))))
   {}
   edges))

;; =============================================================================
;; Threshold + Cap (Pure)
;; =============================================================================

(defn above-threshold?
  "Predicate: does the [node-id score] pair meet the minimum score?"
  [min-score [_ score]]
  (>= (double score) (double min-score)))

(defn threshold-subgraph
  "Filter activation map: keep only nodes >= min-score, cap at max-nodes.

   Input:  {node-id score}, min-score (float), max-nodes (int, optional)
   Output: {node-id score} — filtered and sorted by score desc."
  ([activation-map min-score]
   (threshold-subgraph activation-map min-score nil))
  ([activation-map min-score max-nodes]
   (let [filtered (->> activation-map
                       (filter (partial above-threshold? min-score))
                       (sort-by val >))]
     (into {} (if max-nodes
                (take max-nodes filtered)
                filtered)))))

;; =============================================================================
;; Core Spreading Activation (Pure)
;; =============================================================================

(defn- propagate-once
  "Single propagation step: for each node, compute new activation
   from neighbors using max-operator (not sum, prevents runaway).

   new-activation(n) = max(current(n),
                           damping * max-over-neighbors(activation(neighbor) * edge-weight))"
  [adjacency activations damping]
  (reduce-kv
   (fn [new-acts node neighbors]
     (let [current (get activations node 0.0)
           ;; Max incoming activation from activated neighbors
           neighbor-max (reduce
                         (fn [best {:keys [target weight]}]
                           (let [neighbor-act (get activations target 0.0)
                                 incoming (* damping neighbor-act weight)]
                             (max best incoming)))
                         0.0
                         neighbors)
           ;; Take max of current activation and propagated activation
           new-val (max current neighbor-max)]
       (assoc new-acts node new-val)))
   activations
   adjacency))

(defn- converged?
  "Check if activation values have converged (max absolute delta < threshold)."
  [old-acts new-acts threshold]
  (let [all-keys (into (set (keys old-acts)) (keys new-acts))]
    (every? (fn [k]
              (< (Math/abs (- (double (get new-acts k 0.0))
                              (double (get old-acts k 0.0))))
                 threshold))
            all-keys)))

(defn activate
  "Run spreading activation on a weighted adjacency graph.

   Arguments:
     adjacency - {node-id [{:target id :weight float} ...]}
                 as returned by build-weighted-adjacency
     seeds     - {node-id initial-activation-score}
                 typically from vector similarity search
     opts      - optional map:
       :damping        - decay per hop (default 0.85)
       :max-iterations - convergence limit (default 20)
       :min-activation - pruning threshold (default 0.1)
       :max-nodes      - hard cap on result size (default 50)
       :convergence    - early stop delta (default 1e-6)

   Returns:
     {node-id activation-score}
     sorted by score descending, pruned below min-activation,
     capped at max-nodes."
  [adjacency seeds & [opts]]
  (let [{:keys [damping max-iterations min-activation max-nodes convergence]}
        (merge default-opts opts)

        ;; Ensure all adjacency nodes are in the activation map (start at 0)
        all-nodes (into (set (keys adjacency))
                        (mapcat (comp (partial map :target) val))
                        adjacency)
        initial (merge (zipmap all-nodes (repeat 0.0)) seeds)]

    (loop [activations initial
           iter 0]
      (if (>= iter max-iterations)
        ;; Done — threshold and cap
        (threshold-subgraph activations min-activation max-nodes)
        (let [new-acts (propagate-once adjacency activations damping)]
          (if (converged? activations new-acts convergence)
            (threshold-subgraph new-acts min-activation max-nodes)
            (recur new-acts (inc iter))))))))

;; =============================================================================
;; Cluster Detection (reused from kg_digest.clj label-propagation)
;; =============================================================================

(defn label-propagation
  "Community detection via label propagation on adjacency.

   Each node starts with its own label, then iteratively adopts
   the most common label among its neighbors. Converges when stable.

   Arguments:
     adjacency - {node-id [{:target id :weight float} ...]}
     nodes     - set/seq of node-ids to cluster
     max-iter  - max iterations (default 20)

   Returns: {node-id cluster-label}"
  [adjacency nodes & [max-iter]]
  (let [max-iter (or max-iter 20)
        node-vec (vec (sort (seq nodes)))]
    (loop [labels (zipmap node-vec node-vec)
           iter 0]
      (if (>= iter max-iter)
        labels
        (let [new-labels
              (reduce
               (fn [acc node]
                 (let [neighbors (get adjacency node [])
                       neighbor-labels (keep (fn [{:keys [target]}]
                                               (get labels target))
                                             neighbors)]
                   (if (empty? neighbor-labels)
                     acc
                     ;; Include own label in vote to stabilize convergence
                     (let [all-labels (cons (get labels node) neighbor-labels)
                           freq (frequencies all-labels)
                           max-count (apply max (vals freq))
                           ;; Break ties deterministically: pick lexicographic min
                           best-label (->> freq
                                           (filter #(= max-count (val %)))
                                           (map key)
                                           sort
                                           first)]
                       (assoc acc node best-label)))))
               labels
               (shuffle node-vec))]
          (if (= new-labels labels)
            labels
            (recur new-labels (inc iter))))))))

(defn build-cluster-descriptor
  "Build a cluster descriptor from a label-propagation group entry.
   activation-map provides scores for each node.

   Each member is a [node-id label] pair: a MapEntry when it comes from
   `group-by val` over the label map, a plain vector when built by hand.
   Read with `first`, which accepts both; `key` only accepts a MapEntry and
   throws ClassCastException on a vector."
  [activation-map [label members]]
  (let [node-ids (map first members)]
    {:cluster-id label
     :nodes (mapv (fn [nid]
                    {:id nid :score (get activation-map nid 0.0)})
                  node-ids)
     :size (count node-ids)}))

(defn group-clusters
  "Group activated nodes into clusters.

   Arguments:
     adjacency      - weighted adjacency map
     activation-map - {node-id score} (post-threshold)

   Returns: [{:cluster-id label
              :nodes [{:id node-id :score float} ...]
              :size int}]"
  [adjacency activation-map]
  (let [active-nodes (keys activation-map)
        labels (label-propagation adjacency active-nodes)
        groups (group-by val labels)]
    (->> groups
         (map (partial build-cluster-descriptor activation-map))
         (sort-by :size >)
         vec)))

(defn group-clusters-by-scope
  "Shard active nodes by scope, run label-propagation per shard, tag clusters.

   Same as group-clusters but partitions activated nodes by their owning scope
   before clustering. Each cluster carries its :scope key. Nodes without a
   scope hash to :unscoped.

   Arguments:
     adjacency      - weighted adjacency map
     activation-map - {node-id score} (post-threshold)
     node->scope    - {node-id scope-string} (missing keys -> :unscoped)

   Returns: [{:cluster-id label
              :scope str-or-keyword
              :nodes [{:id node-id :score float} ...]
              :size int}]
   sorted by :size desc."
  [adjacency activation-map node->scope]
  (let [shards (group-by #(get node->scope % :unscoped)
                         (keys activation-map))]
    (->> shards
         (mapcat (fn [[scope nids]]
                   (let [labels    (label-propagation adjacency nids)
                         shard-act (select-keys activation-map nids)
                         groups    (group-by val labels)]
                     (map (fn [g]
                            (assoc (build-cluster-descriptor shard-act g)
                                   :scope scope))
                          groups))))
         (sort-by :size >)
         vec)))

;; =============================================================================
;; Subgraph Edge Extraction (Pure)
;; =============================================================================

(defn both-endpoints-active?
  "Predicate: are both endpoints of an edge in the active node set?"
  [active-set edge]
  (let [[from to] (edge-endpoints edge)]
    (and (contains? active-set from)
         (contains? active-set to))))

(defn annotate-edge-activation
  "Enrich an edge with activation scores for both endpoints."
  [activation-map edge]
  (let [[from to] (edge-endpoints edge)]
    (assoc edge
           :activation-from (get activation-map from 0.0)
           :activation-to (get activation-map to 0.0))))

(defn extract-active-edges
  "Given original edges and activated nodes, return only edges
   where both endpoints are in the active set.

   Input:  edges (raw), activation-map {node-id score}
   Output: [{:from :to :relation :confidence :activation-from :activation-to} ...]"
  [edges activation-map]
  (let [active? (set (keys activation-map))]
    (->> edges
         (filter (partial both-endpoints-active? active?))
         (mapv (partial annotate-edge-activation activation-map)))))