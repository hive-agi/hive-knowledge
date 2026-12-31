;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.link-prediction
  "Link prediction v1 — classical neighborhood heuristics.

   Three scores per candidate pair (u, v) computed from common neighbors:
   - Jaccard          : |Γ(u) ∩ Γ(v)| / |Γ(u) ∪ Γ(v)|
   - Adamic-Adar      : Σ_{w ∈ Γ(u) ∩ Γ(v)} 1 / log(|Γ(w)|)
   - PreferentialAttach: |Γ(u)| · |Γ(v)|

   GraphSAGE-style GNN link prediction is deferred (see plan + caveat
   kanban). This ns delivers the immediately-usable signal: surface
   candidate :depends-on / :refines / :supersedes edges that *look* like
   missing edges based on graph topology.

   Output candidates emit as :knowledge memories — NEVER auto-write KG
   edges (destructive-guard an earlier design decision). User/curator
   reviews and promotes."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- build-adjacency
  "Undirected adjacency by node-id. Drops cut/zero-weight edges. Also
   returns the set of EXISTING directed pairs so we don't suggest
   already-present edges as predictions."
  [edges weight-fn]
  (reduce
   (fn [{:keys [adj existing]} {:keys [from to relation confidence]
                                :or   {confidence 1.0}}]
     (let [w (* (or (weight-fn (norm-relation relation)) 0.0) confidence)]
       (if (and from to (pos? w))
         {:adj      (-> adj
                        (update from (fnil conj #{}) to)
                        (update to   (fnil conj #{}) from))
          :existing (conj existing [from to])}
         {:adj adj :existing existing})))
   {:adj {} :existing #{}}
   edges))

(defn- jaccard
  ^double [^java.util.Set gamma-u ^java.util.Set gamma-v]
  (let [u (count gamma-u)
        v (count gamma-v)
        inter (count (filter gamma-v gamma-u))
        union (- (+ u v) inter)]
    (if (zero? union) 0.0 (/ (double inter) union))))

(defn- adamic-adar
  ^double [gamma-u gamma-v adj]
  (reduce
   (fn [acc w]
     (let [deg (count (get adj w))]
       (if (> deg 1)
         (+ acc (/ 1.0 (Math/log deg)))
         acc)))
   0.0
   (filter gamma-v gamma-u)))

(defn- preferential-attachment
  ^double [gamma-u gamma-v]
  (double (* (count gamma-u) (count gamma-v))))

(defn- pair-scores
  [adj existing u v]
  (when (and (not= u v) (not (existing [u v])))
    (let [gu (get adj u #{})
          gv (get adj v #{})
          j  (jaccard gu gv)]
      (when (pos? j)
        {:from u :to v
         :jaccard j
         :adamic-adar (adamic-adar gu gv adj)
         :preferential-attachment (preferential-attachment gu gv)}))))

(defn predict-for-node
  "Rank candidate predictions for edges *out of* `seed-id`.

   Returns Result<{:seed seed-id
                   :candidates [{:from :to :jaccard :adamic-adar :preferential-attachment} ...]
                   :total long}>.

   opts:
     :limit  long  default 20 — top-n candidates returned
     :score  kw    default :jaccard — sort key (:jaccard | :adamic-adar | :preferential-attachment)"
  ([edges weight-fn seed-id]
   (predict-for-node edges weight-fn seed-id nil))
  ([edges weight-fn seed-id {:keys [limit score]
                             :or   {limit 20 score :jaccard}}]
   (r/rescue (r/err :link-prediction/compute-failed)
     (let [{:keys [adj existing]} (build-adjacency edges weight-fn)
           candidates (->> (keys adj)
                           (keep (fn [v] (pair-scores adj existing seed-id v)))
                           (sort-by (comp - score))
                           (take limit)
                           vec)]
       (r/ok {:seed       seed-id
              :candidates candidates
              :total      (count candidates)})))))

(m/=> predict-for-node [:function
                        [:=> [:cat gs/Arcs gs/WeightFn :any] gs/PredictForNodeResult]
                        [:=> [:cat gs/Arcs gs/WeightFn :any gs/Opts] gs/PredictForNodeResult]])

(defn- predict-all*
  "Global pair-score sweep over a prebuilt adjacency. O(V²) — callers
   must gate on `max-predict-all-nodes` first."
  [adj existing {:keys [per-node max-total score]}]
  (let [nodes (keys adj)
        candidates
        (->> nodes
             (mapcat (fn [u]
                       (->> nodes
                            (keep (fn [v] (pair-scores adj existing u v)))
                            (sort-by (comp - score))
                            (take per-node))))
             (sort-by (comp - score))
             (take max-total)
             vec)]
    (r/ok {:candidates candidates
           :total      (count candidates)
           :score      score})))

(def ^:const max-predict-all-nodes
  "Heap/runtime guard for `predict-all` — the sweep enumerates
   nodes×nodes pairs (O(V²)): 5k nodes is already 25M pair-scores.
   Refuse above this cap instead of hanging/OOMing.
   FOLLOWUP: replace the global V² enumeration with 2-hop candidate
   generation (neighbors-of-neighbors) so the cap can be lifted."
  5000)

(defn predict-all
  "Predict candidate edges globally — for each node, top-`per-node` candidates.

   Caps total at `:max` (default 1000) to keep response bounded. Sort key
   per `:score`. Use case: nightly link-prediction sweep emitting candidate
   :knowledge memories for curator review.

   Refuses graphs above `max-predict-all-nodes` distinct nodes with
   r/err :link-predict/graph-too-large (O(V²) pair enumeration)."
  ([edges weight-fn]
   (predict-all edges weight-fn nil))
  ([edges weight-fn {:keys [per-node max-total score]
                     :or   {per-node 5 max-total 1000 score :jaccard}}]
   (r/rescue (r/err :link-prediction/predict-all-failed)
     (let [{:keys [adj existing]} (build-adjacency edges weight-fn)
           node-n (count adj)]
       (if (> node-n max-predict-all-nodes)
         (r/err :link-predict/graph-too-large
                {:nodes node-n :cap max-predict-all-nodes})
         (predict-all* adj existing
                       {:per-node per-node :max-total max-total :score score}))))))

(m/=> predict-all [:function
                   [:=> [:cat gs/Arcs gs/WeightFn] gs/PredictAllResult]
                   [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/PredictAllResult]])
