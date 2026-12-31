;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.louvain
  "Louvain modularity optimization — Phase 1 local-move.

   Each node iteratively moves to the neighbor community giving the
   largest positive modularity gain. Iteration stops when no node moves.

   Deterministic: nodes are visited in sorted order, ties broken by
   neighbor-community lexicographic order.

   This is a faithful single-level Louvain (Phase 1). Phase 2 (community
   aggregation + recursion) is left as a follow-up; the produced labels
   already give reasonable communities for KG-scale graphs."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-resolution 1.0)
(def ^:const default-max-iter   30)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- build-graph
  "Convert edge seq → undirected weighted graph.

   Returns {:adj    {node-id {neighbor-id weight}}
            :degree {node-id total-edge-weight}
            :m      total-edge-weight (×2 sum, kept as 2m)}
   Skipped: edges where weight-fn returns 0 (cuts) or weight*confidence ≤ 0."
  [edges weight-fn]
  (let [merge-w (fnil + 0.0)]
    (reduce
     (fn [{:keys [adj degree m]} {:keys [from to relation confidence]
                                  :or {confidence 1.0}}]
       (let [rel (norm-relation relation)
             w   (* (or (weight-fn rel) 0.0) confidence)]
         (if (pos? w)
           {:adj    (-> adj
                        (update-in [from to] merge-w w)
                        (update-in [to from] merge-w w))
            :degree (-> degree
                        (update from merge-w w)
                        (update to   merge-w w))
            :m      (+ m w)}
           {:adj adj :degree degree :m m})))
     {:adj {} :degree {} :m 0.0}
     edges)))

(defn modularity
  "Newman modularity Q for a community assignment. O(E+V), normalized.

   Q = Σ_c [ Σ_in(c)/2m − γ·(Σ_tot(c)/2m)² ]

   where Σ_in(c) sums intra-community adjacency weights (adj stores both
   directions, so each undirected intra-edge is counted twice — matching the
   2m degree normalization), Σ_tot(c) sums node degrees in c, γ = resolution.

   Previous impl summed only the numerator (returned 2m·Q) AND was O(V²) over
   all label pairs — see GAV2-CAVEAT-LEIDEN graft #1."
  [{:keys [adj degree m]} labels resolution]
  (if (or (zero? m) (empty? labels))
    0.0
    (let [two-m (* 2.0 m)
          tot (reduce-kv (fn [acc node c]
                           (update acc c (fnil + 0.0) (get degree node 0.0)))
                         {} labels)
          in  (reduce-kv
               (fn [acc i nbrs]
                 (let [ci (get labels i)]
                   (reduce-kv (fn [a j w]
                                (if (= ci (get labels j))
                                  (update a ci (fnil + 0.0) w)
                                  a))
                              acc nbrs)))
               {} adj)]
      (reduce (fn [q c]
                (let [sin  (get in c 0.0)
                      stot (get tot c 0.0)]
                  (+ q (- (/ sin two-m)
                          (* resolution (/ (* stot stot) (* two-m two-m)))))))
              0.0
              (keys tot)))))

(m/=> modularity [:=> [:cat [:map [:adj :map] [:degree :map] [:m number?]] gs/LabelMap number?] :double])

(defn- delta-modularity
  "ΔQ for moving node i from its current community to candidate c.

   ΔQ = (k_{i,c} - k_{i,a∖i}) / m
      - resolution * k_i * (Σ_tot(c) - Σ_tot(a) + k_i) / (2m²)

   where k_{i,c} = sum of i's edges to nodes in c (excl. self),
         k_{i,a∖i} = sum of i's edges to nodes in i's current community (excl. self),
         Σ_tot(x) = total degree of community x,
         k_i = degree of i.

   Derived from Newman's modularity Q = Σ_c[Σ_in(c)/2m - (Σ_tot(c)/2m)²]
   under a node-move transformation (excluding self-loops, assumed 0)."
  [{:keys [degree m]} labels community-degrees ki-by-c node resolution]
  (let [ki     (get degree node 0.0)
        cur-c  (get labels node)
        ki-cur (get ki-by-c cur-c 0.0)]
    (fn [target-c]
      (let [ki-target (get ki-by-c target-c 0.0)
            tot-cur   (get community-degrees cur-c 0.0)
            tot-tgt   (get community-degrees target-c 0.0)
            term-edges (/ (- ki-target ki-cur) m)
            term-deg  (* resolution
                         (/ (* ki (+ (- tot-tgt tot-cur) ki))
                            (* 2.0 m m)))]
        (- term-edges term-deg)))))

(defn- best-move
  "Pick the community move with largest positive ΔQ for node i.

   Uses the full Louvain ΔQ accounting for both the gain from joining a
   new community and the loss from leaving the current one."
  [{:keys [adj] :as graph} labels community-degrees node resolution]
  (let [neighbors (get adj node {})
        cur-c     (get labels node)
        ki-by-c   (reduce-kv
                   (fn [acc nbr w]
                     (if (= nbr node)
                       acc
                       (update acc (get labels nbr) (fnil + 0.0) w)))
                   {}
                   neighbors)
        delta-fn  (delta-modularity graph labels community-degrees ki-by-c node resolution)
        candidates (for [c (keys ki-by-c)
                         :when (not= c cur-c)]
                     {:c c :delta (delta-fn c)})
        sorted     (sort-by (juxt (comp - :delta) (comp str :c)) candidates)]
    (first sorted)))

(defn- update-community-degrees
  [community-degrees old-c new-c node-degree]
  (-> community-degrees
      (update old-c (fnil - 0.0) node-degree)
      (update new-c (fnil + 0.0) node-degree)))

(defn detect-communities
  "Run Phase-1 Louvain. Each node starts in its own community.

   Returns Result<{:labels {node-id community-id}
                   :modularity double
                   :communities int
                   :iters int}>."
  ([edges weight-fn]
   (detect-communities edges weight-fn nil))
  ([edges weight-fn {:keys [resolution max-iter]
                     :or {resolution default-resolution
                          max-iter   default-max-iter}}]
   (let [{:keys [degree m] :as graph} (build-graph edges weight-fn)
         nodes (vec (sort (keys degree)))]
     (if (or (empty? nodes) (zero? m))
       (r/ok {:labels {} :modularity 0.0 :communities 0 :iters 0})
       (loop [labels         (zipmap nodes nodes)
              comm-deg       (into {} (map (fn [n] [n (get degree n 0.0)])) nodes)
              iter           0]
         (let [{:keys [labels* comm-deg* changed?]}
               (reduce
                (fn [{:keys [labels* comm-deg* changed?]} node]
                  (if-let [{:keys [c delta]} (best-move graph labels* comm-deg* node resolution)]
                    (if (pos? delta)
                      (let [old-c (get labels* node)
                            kn    (get degree node 0.0)]
                        {:labels*   (assoc labels* node c)
                         :comm-deg* (update-community-degrees comm-deg* old-c c kn)
                         :changed?  true})
                      {:labels* labels* :comm-deg* comm-deg* :changed? changed?})
                    {:labels* labels* :comm-deg* comm-deg* :changed? changed?}))
                {:labels* labels :comm-deg* comm-deg :changed? false}
                nodes)]
           (if (or (not changed?) (>= (inc iter) max-iter))
             (r/ok {:labels       labels*
                    :modularity   (modularity graph labels* resolution)
                    :communities  (count (set (vals labels*)))
                    :iters        (inc iter)})
             (recur labels* comm-deg* (inc iter)))))))))

(m/=> detect-communities [:function
                          [:=> [:cat gs/Arcs gs/WeightFn] gs/LouvainResult]
                          [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/LouvainResult]])
