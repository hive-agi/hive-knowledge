;; Copyright 2026 Pedro Branquinho
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.synthetic-quality
  "Conductance scoring + backfill for synthetic (emergent) nodes (GAV2-X.3).

   Conductance φ(S) = cut(S) / min(vol(S), vol(V\\S)) over a binary partition.
   Lower is tighter; range [0,1]. A synth-* cluster with φ > 0.5 is mostly
   bleeding edges outside its members — usually noise. Catchup currently dumps
   the top-10-by-confidence synthetics without quality control; this ns:

   1. Provides a single-pass `conductances-for-synthetics` that scores N
      synthetics over one edge traversal — O(|E| + matches) via an inverted
      member index; complement volume derived from the global 2W total.
   2. Provides a `backfill!` IO entrypoint that persists scores onto
      `:kg-synthetic/conductance`.
   3. Provides a `passes-threshold?` predicate for downstream filters.

   Pure-vs-effect split: the scoring core is pure; IO is wrapped behind
   requiring-resolve so this ns stays compile-decoupled from hive-mcp."
  (:require [hive-dsl.result :as r]
            [taoensso.timbre :as log]))

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- member-sets
  "Index synthetics for fast in-set lookup. Returns vec of
   [synth-id member-set]."
  [synthetics]
  (mapv (fn [s]
          [(or (:kg-synthetic/id s) (:id s))
           (set (or (:kg-synthetic/members s) (:members s)))])
        synthetics))

(defn- inverted-member-index
  "Build {node-id #{synth-id}} from a member-sets index ([synth-id member-set]).
   One-time O(sum-of-member-counts) build; lets the edge pass touch only the
   synthetics that actually contain an endpoint (kills the O(E*S) :else scan)."
  [idx]
  (reduce (fn [acc [sid mset]]
            (reduce (fn [a node] (update a node (fnil conj #{}) sid))
                    acc
                    mset))
          {}
          idx))

(defn conductances-for-synthetics
  "Pure: compute conductance phi(S) for each synthetic in ONE pass over `edges`.

   Edges: seq of {:from :to :relation :confidence}.
   Synthetics: seq of maps with at minimum :kg-synthetic/id + :kg-synthetic/members.
   weight-fn: (relation-kw -> double in [0,1]); zero/negative -> edge skipped.

   Semantics (undirected weighted volume/cut, per Leiden/graph theory; edge
   direction is IGNORED, so phi is direction-flip invariant):
   - boundary edge (exactly one endpoint in S): cut += w, vol(S) += w
   - internal edge (both endpoints in S):       vol(S) += 2w
   - phi(S) = cut / min(vol(S), vol(V\\S)), always in [0,1] since
     cut <= vol(S) and cut <= vol(V\\S).

   Complexity: O(E + matches) via the inverted member index {node #{synth-id}}
   - each edge only touches synthetics containing one of its endpoints.

   The complement volume is DERIVED, never accumulated. Derivation:
     vol(S)     = internal 2w + boundary w   (degree mass of members)
     vol(V\\S)  = external 2w + boundary w   (degree mass of non-members)
     2W_total   = sum over ALL edges of 2w  = vol(S) + vol(V\\S)
     =>  vol(V\\S) = 2W_total - vol(S)

   Returns {synth-id phi-or-nil} covering EVERY synthetic in the input.
   phi is nil when min(vol(S), vol(V\\S)) = 0 (empty members, no weighted
   incident edges, or S spans the whole graph) - unscoreable; callers must
   skip nils before persisting."
  [edges weight-fn synthetics]
  (let [idx     (member-sets synthetics)
        node->s (inverted-member-index idx)
        init    {:total-2w 0.0
                 :by-sid   (zipmap (map first idx)
                                   (repeat {:cut 0.0 :vol-in 0.0}))}
        bump    (fn [acc sid k amount]
                  (update-in acc [:by-sid sid k] + amount))
        step    (fn [acc {:keys [from to relation confidence]
                          :or   {confidence 1.0}}]
                  (let [w (* (or (weight-fn (norm-relation relation)) 0.0)
                             confidence)]
                    (if (and from to (pos? w))
                      (let [sf  (get node->s from #{})
                            st  (get node->s to #{})
                            acc (update acc :total-2w + (* 2.0 w))
                            ;; from-side synthetics: internal if `to` also in,
                            ;; else boundary (cut += w, vol-in += w)
                            acc (reduce (fn [a sid]
                                          (if (contains? st sid)
                                            (bump a sid :vol-in (* 2.0 w))
                                            (-> a
                                                (bump sid :cut w)
                                                (bump sid :vol-in w))))
                                        acc sf)
                            ;; to-side synthetics: internal already counted via
                            ;; the from-side pass; only boundary remains
                            acc (reduce (fn [a sid]
                                          (if (contains? sf sid)
                                            a
                                            (-> a
                                                (bump sid :cut w)
                                                (bump sid :vol-in w))))
                                        acc st)]
                        acc)
                      acc)))
        {:keys [total-2w by-sid]} (reduce step init edges)]
    (reduce-kv
     (fn [acc sid {:keys [cut vol-in]}]
       ;; vol-out = 2W_total - vol(S); see derivation in docstring
       (let [vol-out (- total-2w vol-in)
             denom   (min vol-in vol-out)]
         (assoc acc sid (when (pos? denom) (double (/ cut denom))))))
     {}
     by-sid)))

(defn passes-threshold?
  "True if synth's stored conductance is ≤ threshold, OR if no conductance
   is stored (we don't punish unknowns — backfill drives the decision)."
  [synth threshold]
  (let [phi (:kg-synthetic/conductance synth)]
    (or (nil? phi) (<= phi threshold))))

(defn filter-by-conductance
  "Drop synthetics whose stored conductance exceeds `threshold`.
   Synthetics without a stored value pass through (treat as 'unscored')."
  [synthetics threshold]
  (filterv #(passes-threshold? % threshold) synthetics))

;; -----------------------------------------------------------------------------
;; IO entrypoint (effects isolated)
;; -----------------------------------------------------------------------------

(defn- safe-resolve
  [sym]
  (try (requiring-resolve sym)
       (catch Exception e
         (log/debug "resolve failed:" sym (.getMessage e))
         nil)))

(defn backfill!
  "Compute conductances for the given synthetics and persist them onto
   :kg-synthetic/conductance.

   Args:
     edges       - seq of {:from :to :relation :confidence} (from IKgReader)
     weight-fn   - (rel -> double)
     synthetics  - seq of synthetic-node maps (from get-all-synthetics)

   Unscoreable synthetics (phi nil: empty members / zero min-volume) are
   counted as :skipped and never transacted.

   Returns Result<{:scored int :persisted int :skipped int}>. Writes only
   touch :kg-synthetic/conductance (no destructive mutation of identity or
   membership)."
  [edges weight-fn synthetics]
  (r/rescue (r/err :synthetic-quality/backfill-failed)
    (let [phi-by-id (conductances-for-synthetics edges weight-fn synthetics)
          scored    (into {} (filter (comp some? val)) phi-by-id)
          tx-fn     (safe-resolve 'hive-mcp.knowledge-graph.connection/transact!)
          to-tx     (mapv (fn [[sid phi]]
                            {:kg-synthetic/id sid
                             :kg-synthetic/conductance (double phi)})
                          scored)]
      (cond
        (empty? to-tx)
        (r/ok {:scored 0 :persisted 0 :skipped (count synthetics)})

        (nil? tx-fn)
        (do (log/warn "synthetic-quality/backfill!: kg connection unavailable; returning scores without persistence")
            (r/ok {:scored (count scored)
                   :persisted 0
                   :skipped (- (count synthetics) (count scored))
                   :phi-by-id scored}))

        :else
        (do (tx-fn to-tx)
            (r/ok {:scored (count scored)
                   :persisted (count to-tx)
                   :skipped (- (count synthetics) (count scored))}))))))