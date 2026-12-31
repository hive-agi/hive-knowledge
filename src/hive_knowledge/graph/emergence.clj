;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.emergence
  "L3 Emergence Detection — discovers clusters of structurally similar
   entries and creates synthetic L3 nodes representing emergent concepts.

   Builds on structural similarity (hive-knowledge.similarity)
   and synthetic CRUD (hive-knowledge.graph.synthetic).

   Per an earlier design decision: L3 patterns are emergent,
   not stored as raw entries, but as synthesized clusters that project
   onto L2 entries via :projects-to edges.

   Detection pipeline:
   1. Build signature index for all nodes in scope
   2. Find structural roles (groups of identical signatures)
   3. Expand roles via fuzzy similarity matching (threshold-based)
   4. Score clusters by cohesion and size
   5. Filter by minimum confidence threshold
   6. Create synthetic L3 nodes for qualifying clusters

   SOLID-S: Single Responsibility - emergence detection only.
   SOLID-O: Open for extension via custom clustering strategies.
   CLARITY-A: Bounded by scope — processes one project at a time."
  (:require [hive-knowledge.graph.similarity :as sim]
            [hive-knowledge.graph.synthetic :as synth]
            [hive-knowledge.graph.community :as community]
            [hive-cache.mem-guard :as memg]
            [hive-knowledge.host.kg :as edges]
            [clojure.set :as set]
            [taoensso.timbre :as log]
            [clojure.string :as str]
            [hive-knowledge.graph.emergence-guard :as guard]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Cluster Scoring
;; =============================================================================

(defn- mean
  "Compute arithmetic mean of a collection of numbers.
   Returns 0.0 for empty collections."
  [coll]
  (if (empty? coll)
    0.0
    (/ (reduce + 0.0 coll) (count coll))))

(def ^:const ideal-min-size
  "Lower bound of the attractor sweet spot (3-12 members)."
  3)

(def ^:const ideal-max-size
  "Upper bound of the attractor sweet spot; size signal decays beyond it."
  12)

(def ^:const hard-max-size
  "Clusters larger than this are blobs, not attractors — rejected outright."
  15)

(defn- ensure-scoped!
  "Refuse unscoped emergence. Unscoped detection builds a signature index
   over the entire KG and hangs; scope is mandatory at every entry point."
  [scope]
  (when (str/blank? (str scope))
    (throw (ex-info "Emergence detection requires :scope (unscoped scans hang on the full KG)"
                    {:error :scope-required}))))

(defn- cluster-cohesion
  "Calculate the average pairwise structural similarity within a cluster.

   Given a signature index and a set of member node IDs, compute the
   mean structural similarity across all pairs. This measures how
   'tight' the cluster is — high cohesion means members are genuinely
   structurally similar.

   Arguments:
     sig-index - Pre-computed signature index {node-id -> signature}
     member-ids - Collection of node IDs in the cluster

   Returns:
     Float in [0.0, 1.0] — average pairwise similarity."
  [sig-index member-ids]
  (let [members (vec member-ids)
        n (count members)]
    (if (< n 2)
      1.0  ;; Single-member cluster is trivially cohesive
      (let [pairs (for [i (range n)
                        j (range (inc i) n)]
                    [(nth members i) (nth members j)])
            scores (map (fn [[a b]]
                          (let [sig-a (get sig-index a)
                                sig-b (get sig-index b)]
                            (if (and sig-a sig-b)
                              (:score (sim/structural-similarity sig-a sig-b))
                              0.0)))
                        pairs)]
        (mean scores)))))

(defn- cluster-confidence
  "Calculate confidence score for a candidate cluster.

   Combines:
   - Cohesion (internal similarity): weight 0.6
   - Size signal (PENALIZES member count): weight 0.2
   - Edge density (how interconnected members are): weight 0.2

   The size signal peaks for 3-12 member attractors and decays toward 0 for
   larger member sets — large clusters are blobs (structural-role grab-bags),
   not topical attractors, and must not be rewarded for their size.

   Arguments:
     sig-index  - Pre-computed signature index
     member-ids - Collection of node IDs
     cohesion   - Pre-computed cohesion score (or nil to compute)

   Returns:
     Float in [0.0, 1.0] — aggregate confidence."
  [sig-index member-ids & [{:keys [cohesion]}]]
  (let [members (set member-ids)
        n (count members)
        cohesion-score (or cohesion (cluster-cohesion sig-index member-ids))

        ;; Size signal: ramps to 1.0 by ideal-min, plateaus across the
        ;; sweet spot, then decays so blobs score near 0.
        size-signal (cond
                      (< n ideal-min-size) (/ (double n) ideal-min-size)
                      (<= n ideal-max-size) 1.0
                      :else (max 0.0
                                 (- 1.0 (/ (double (- n ideal-max-size))
                                           (double ideal-max-size)))))

        ;; Edge density: proportion of member pairs connected by any edge
        max-pairs (if (< n 2) 1 (/ (* n (dec n)) 2))
        all-inter-edges (edges/find-edges-between members)
        unique-pairs (->> all-inter-edges
                          (map (fn [e]
                                 (let [f (:kg-edge/from e)
                                       t (:kg-edge/to e)]
                                   (if (pos? (compare f t)) [f t] [t f]))))
                          set)
        inter-edges (count unique-pairs)
        density (/ (double inter-edges) (double max-pairs))]

    (+ (* 0.6 cohesion-score)
       (* 0.2 size-signal)
       (* 0.2 density))))

;; =============================================================================
;; Emergence Detection
;; =============================================================================

(defn- existing-synthetic-covers?
  "Check if an existing synthetic node already covers a set of members.

   Returns true if there's a synthetic node whose members overlap
   sufficiently (>= 70%) with the candidate members.

   Checks all synthetics (both scoped and unscoped) to prevent duplicates."
  [candidate-members _scope]
  (let [;; Get ALL synthetics regardless of scope for dedup check
        existing (synth/get-all-synthetics)
        candidate-set (set candidate-members)]
    (some (fn [existing-synth]
            (let [existing-members (set (:kg-synthetic/members existing-synth))
                  overlap (count (set/intersection candidate-set existing-members))
                  max-size (max (count candidate-set) (count existing-members))]
              (when (pos? max-size)
                (>= (/ (double overlap) max-size) 0.7))))
          existing)))

(defn detect-emergent-clusters
  "Detect clusters of topically-related entries that may represent
   emergent L3 concepts.

   Pipeline (community-seeded — topical, NOT structural-role homology):
   1. Louvain community detection over the scoped subgraph (topical seed)
   2. Keep only communities within the attractor size band
   3. Secondary structural-cohesion filter over each community core
   4. Score by cohesion, size (size-penalized), and edge density
   5. Filter by minimum confidence AND hard size cap (blobs rejected)
   6. Deduplicate against existing synthetic nodes

   REQUIRES :scope — unscoped detection hangs on the full KG.

   Arguments:
     opts - Optional map:
            :scope                - REQUIRED project scope
            :confidence-threshold - Min confidence to report cluster (default: 0.4)
            :min-cluster-size     - Minimum members per cluster (default: 2)
            :max-cluster-size     - Hard cap; larger clusters rejected (default: hard-max-size)
            :max-clusters         - Maximum clusters to return (default: 20)
            :include-existing     - Include clusters overlapping existing synthetics (default: false)
            :threshold            - Secondary cohesion-filter threshold
            :resolution :max-iter - Forwarded to the Louvain community stage

   Returns:
     Vector of candidate cluster maps, sorted by confidence descending."
  [& [opts]]
  (let [{:keys [scope confidence-threshold
                min-cluster-size max-cluster-size max-clusters include-existing]
         :or {confidence-threshold 0.4
              min-cluster-size 2
              max-cluster-size hard-max-size
              max-clusters 20
              include-existing false}} opts

        _ (ensure-scoped! scope)

        sig-index (sim/build-signature-index {:scope scope})

        ;; Step 1+2: Louvain community seed, kept within the attractor size band
        community-result (community/detect-scoped scope opts)
        communities (if (r/err? community-result)
                      []
                      (community/labels->communities
                       (:labels (:ok community-result))
                       {:min-size min-cluster-size :max-size max-cluster-size}))
        _ (log/debug "Emergence detection: indexed" (count sig-index) "nodes,"
                     (count communities) "communities in scope" scope)

        ;; Step 3+4: secondary structural-cohesion filter, then score
        scored-clusters
        (keep (fn [{:keys [community members]}]
                (let [core (community/cohesion-filter sig-index members opts)]
                  (when (seq core)
                    (let [cohesion (cluster-cohesion sig-index core)
                          confidence (cluster-confidence sig-index core
                                                         {:cohesion cohesion})]
                      {:members core
                       :member-count (count core)
                       :cohesion cohesion
                       :confidence confidence
                       :role-key community
                       :scope scope}))))
              communities)

        ;; Step 5: Filter by confidence AND hard size cap (reject blobs)
        qualifying (->> scored-clusters
                        (filter #(>= (:confidence %) confidence-threshold))
                        (filter #(>= (:member-count %) min-cluster-size))
                        (filter #(<= (:member-count %) max-cluster-size)))

        ;; Step 6: Deduplicate against existing synthetic nodes
        deduped (if include-existing
                  qualifying
                  (remove #(existing-synthetic-covers? (:members %) scope)
                          qualifying))]

    (->> deduped
         (sort-by :confidence >)
         (take max-clusters)
         vec)))

;; =============================================================================
;; Synthetic Node Creation
;; =============================================================================

(defn- derive-synthetic-type
  "Derive the synthetic type for a cluster based on its structural characteristics.

   Heuristics:
   - If members share :co-accessed edges → :co-access
   - If members share :implements edges → :decision-cluster
   - If members share :refines edges → :workflow-step
   - Default: :semantic-cluster"
  [sig-index members]
  (let [member-sigs (keep #(get sig-index %) members)
        all-out-types (mapcat #(keys (:outgoing-types %)) member-sigs)
        out-freq (frequencies all-out-types)
        dominant-type (when (seq out-freq)
                        (key (apply max-key val out-freq)))]
    (case dominant-type
      :co-accessed       :co-access
      :implements        :decision-cluster
      :refines           :workflow-step
      :depends-on        :semantic-cluster
      ;; default
      :semantic-cluster)))

(defn- generate-cluster-label
  "Generate a human-readable label for a cluster.

   Format: '<type> cluster (<n> members)'
   e.g., 'co-access cluster (5 members)'"
  [synth-type member-count]
  (str (name synth-type) " cluster (" member-count " members)"))

(defn create-synthetic-node!
  "Create a synthetic L3 node from a detected emergent cluster.

   Before ANY KG write the cluster is validated (KG-write-guard axiom
   20260429130205): every member must resolve to a live entry (dangling
   members abort creation wholesale — fails closed) and the synthetic scope
   is DERIVED from the members' actual project scopes, not the caller's
   declared scope. A mixed-scope cluster with no common ancestor is rejected.

   Arguments:
     cluster - A cluster map with at minimum:
               :members    - Set of member node IDs
               :confidence - Cluster confidence score (optional, default 0.5)
               :scope      - Declared scope (fallback for scope-less members)
     opts    - Optional overrides:
               :type       - Force synthetic type (auto-derived if nil)
               :label      - Custom label (auto-generated if nil)
               :sig-index  - Pre-computed signature index for type derivation

   Returns:
     The synthetic node ID string.

   Throws ex-info {:error <category>} when validation rejects the cluster;
     callers treat this as a skip, never a partial write.

   Side effects:
     - Creates :kg-synthetic/* entity in KG (validated members + derived scope)
     - Creates :projects-to edges for each member"
  [cluster & [opts]]
  {:pre [(set? (:members cluster))
         (>= (count (:members cluster)) 2)]}
  (let [{:keys [members confidence scope]} cluster
        {:keys [type label sig-index]} opts

        validation (guard/validate-cluster members scope)
        _ (when (r/err? validation)
            (throw (ex-info "Synthetic creation rejected: cluster failed validation"
                            {:error (:error validation)
                             :details (dissoc validation :error)})))
        {v-scope :scope v-members :members} (:ok validation)

        synth-type (or type
                       (when sig-index
                         (derive-synthetic-type sig-index v-members))
                       :semantic-cluster)

        synth-label (or label
                        (generate-cluster-label synth-type (count v-members)))

        synth-id (synth/create-synthetic!
                  (cond-> {:type synth-type
                           :members v-members
                           :confidence (or confidence 0.5)
                           :label synth-label}
                    v-scope (assoc :scope v-scope)))

        edge-ids (synth/add-projection-edges-batch!
                  synth-id (vec v-members)
                  (when v-scope {:scope v-scope}))]

    (log/info "Created L3 synthetic node"
              {:synth-id synth-id
               :type synth-type
               :members (count v-members)
               :edges (count edge-ids)
               :confidence (or confidence 0.5)
               :scope v-scope})

    synth-id))

;; =============================================================================
;; Batch Operations
;; =============================================================================

;; =============================================================================
;; Synthetic-created listeners (plan KG-LIFECYCLE, amendment A3)
;; =============================================================================

(defonce ^{:doc "Listeners called after detect-and-create! writes a synthetic:
   {listener-id (fn [synth-id scope])}. Registered by other stages (distill)
   from their install path; emergence knows none of them."}
  synthetic-listeners
  (atom {}))

(defn register-synthetic-listener!
  "Register (or replace) listener `id`, a (fn [synth-id scope]) called after
   each synthetic emergence creates. Returns `id`."
  [id f]
  (swap! synthetic-listeners assoc id f)
  id)

(m/=> register-synthetic-listener! [:=> [:cat :keyword ifn?] :keyword])

(defn unregister-synthetic-listener!
  "Remove listener `id`. Returns `id`."
  [id]
  (swap! synthetic-listeners dissoc id)
  id)

(m/=> unregister-synthetic-listener! [:=> [:cat :keyword] :keyword])

(defn notify-synthetic-created!
  "Call every listener in `listeners` (default: the registered ones) for
   `synth-id`, each on its own future so creation never waits on a listener.
   A listener that throws is logged and never reaches emergence. Returns the
   futures (tests deref them)."
  ([synth-id scope] (notify-synthetic-created! @synthetic-listeners synth-id scope))
  ([listeners synth-id scope]
   (mapv (fn [[id f]]
           (future
             (try (f synth-id scope)
                  (catch Throwable t
                    (log/warn "emergence: synthetic listener failed"
                              {:listener id :synth-id synth-id :error (ex-message t)})
                    nil))))
         listeners)))

(m/=> notify-synthetic-created! [:function
                                 [:=> [:cat :string [:maybe :string]] [:vector :any]]
                                 [:=> [:cat [:map-of :keyword ifn?] :string [:maybe :string]] [:vector :any]]])

(defn detect-and-create!
  "End-to-end emergence detection and synthetic node creation.

   Detects emergent clusters and creates synthetic L3 nodes for each that
   passes validation. Idempotent: skips clusters already represented by an
   existing synthetic (same member-set). Aborts wholesale under heap
   pressure — best-effort background enrichment must never push an
   already-stressed JVM toward OOM.

   REQUIRES :scope — unscoped detection hangs on the full KG.

   Arguments:
     opts - Same as detect-emergent-clusters, plus:
            :dry-run   - If true, detect but don't create (default: false)
            :type      - Force synthetic type for all created nodes

   Returns:
     {:detected <n> :created <n> :skipped <n>
      :clusters [...] :synth-ids [...] :aborted <kw>}"
  [& [opts]]
  (let [{:keys [dry-run type]} opts
        scope (:scope opts)
        _ (ensure-scoped! scope)
        {heap-level :level heap-pct :heap-pct} (memg/check nil nil)]
    (if (and (not dry-run) (not= :ok heap-level))
      (do (log/warn "Emergence aborted under heap pressure — deferring to next catchup"
                    {:level heap-level :heap-pct heap-pct :scope scope})
          {:detected 0 :created 0 :skipped 0 :synth-ids []
           :clusters [] :aborted :heap-pressure})
      (let [sig-index (sim/build-signature-index {:scope scope})

            clusters (detect-emergent-clusters opts)
            detected (count clusters)

            existing-member-sets
            (if dry-run
              #{}
              (into #{} (map #(set (:kg-synthetic/members %)))
                    (synth/get-all-synthetics scope)))

            _ (log/info "Emergence detection complete"
                        {:detected detected :scope scope :dry-run dry-run
                         :existing-synthetics (count existing-member-sets)})

            results (if dry-run
                      {:created 0 :skipped 0 :synth-ids []}
                      (reduce
                       (fn [acc cluster]
                         (if (contains? existing-member-sets (set (:members cluster)))
                           (update acc :skipped inc)
                           (try
                             (let [synth-id (create-synthetic-node!
                                             cluster
                                             {:type type
                                              :sig-index sig-index})]
                               (notify-synthetic-created! synth-id scope)
                               (-> acc
                                   (update :created inc)
                                   (update :synth-ids conj synth-id)))
                             (catch Exception e
                               (log/warn "Failed to create synthetic for cluster"
                                         {:error (.getMessage e)
                                          :members (count (:members cluster))})
                               (update acc :skipped inc)))))
                       {:created 0 :skipped 0 :synth-ids []}
                       clusters))]

        (merge {:detected detected
                :clusters clusters}
               results)))))

;; =============================================================================
;; Emergence Report (for MCP tool integration)
;; =============================================================================

(defn emergence-report
  "Generate a human-readable emergence detection report.
   Suitable for returning from MCP tool calls.

   REQUIRES :scope — unscoped detection hangs on the full KG.

   Arguments:
     opts - Same as detect-emergent-clusters

   Returns:
     {:scope <scope> :total-nodes <n> :clusters-detected <n>
      :clusters [{:members [...] :cohesion <n> :confidence <n>
                  :suggested-type <kw> :suggested-label <str>}]
      :existing-synthetics <n>}"
  [& [opts]]
  (let [scope (:scope opts)
        _ (ensure-scoped! scope)
        sig-index (sim/build-signature-index {:scope scope})
        clusters (detect-emergent-clusters opts)
        existing-count (count (synth/get-all-synthetics scope))]
    {:scope scope
     :total-nodes (count sig-index)
     :clusters-detected (count clusters)
     :clusters (mapv (fn [c]
                       (let [synth-type (derive-synthetic-type sig-index (:members c))]
                         (-> c
                             (update :members vec)
                             (assoc :suggested-type synth-type)
                             (assoc :suggested-label
                                    (generate-cluster-label synth-type (:member-count c))))))
                     clusters)
     :existing-synthetics existing-count}))