;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.cluster-quality
  "Modularity Q + conductance metrics for community/cluster validation.

   Modularity Q:
     Q = Σ_c [ e_c/m - (a_c / 2m)² ]
     where e_c = sum of weights of edges inside community c
           a_c = sum of degrees of nodes in c
           m   = total edge weight
     Range [-0.5, 1.0]; higher = better separation.

   Conductance(c):
     φ(c) = cut(c) / min(vol(c), vol(V\\c))
     where cut(c) = edges leaving c
           vol(c) = sum of degrees of nodes in c
     Range [0, 1]; lower = tighter community.

   Use cases:
   - Post-refactor: did extracting ns improve modularity?
   - Synth-cluster filter: drop synth-* clusters with conductance > threshold."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn- accumulate-graph
  "Single pass over edges → degree map + total edge weight."
  [edges weight-fn]
  (reduce
   (fn [{:keys [degree m]} {:keys [from to relation confidence]
                            :or   {confidence 1.0}}]
     (let [w (* (or (weight-fn (norm-relation relation)) 0.0) confidence)]
       (if (and from to (pos? w))
         {:degree (-> degree
                      (update from (fnil + 0.0) w)
                      (update to   (fnil + 0.0) w))
          :m      (+ m w)}
         {:degree degree :m m})))
   {:degree {} :m 0.0}
   edges))

(defn modularity-q
  "Newman modularity Q for a community labelling.

   `labels` = {node-id community-id}.

   Returns Result<{:q double :communities int :m double}>."
  ([edges weight-fn labels]
   (modularity-q edges weight-fn labels nil))
  ([edges weight-fn labels {:keys [resolution] :or {resolution 1.0}}]
   (r/rescue (r/err :modularity-q/compute-failed)
     (let [{:keys [degree m]} (accumulate-graph edges weight-fn)]
       (if (or (zero? m) (empty? labels))
         (r/ok {:q 0.0 :communities 0 :m m})
         (let [two-m (* 2.0 m)
               edge-w (reduce
                       (fn [acc {:keys [from to relation confidence]
                                 :or {confidence 1.0}}]
                         (let [w (* (or (weight-fn (norm-relation relation)) 0.0) confidence)]
                           (if (and (pos? w) (= (get labels from) (get labels to)))
                             (+ acc w)
                             acc)))
                       0.0
                       edges)
               ;; community degree sums
               comm-deg (reduce-kv
                         (fn [acc node c]
                           (update acc c (fnil + 0.0) (get degree node 0.0)))
                         {}
                         labels)
               sum-comm-deg-sq
               (reduce + 0.0
                       (map (fn [[_ a]] (* a a)) comm-deg))
               q (- (/ edge-w m)
                    (* resolution (/ sum-comm-deg-sq (* two-m two-m))))]
           (r/ok {:q (double q)
                  :communities (count comm-deg)
                  :m m})))))))

(m/=> modularity-q [:function
                    [:=> [:cat gs/Arcs gs/WeightFn gs/LabelMap] gs/ModularityResult]
                    [:=> [:cat gs/Arcs gs/WeightFn gs/LabelMap gs/Opts] gs/ModularityResult]])

(defn conductance
  "Conductance per community.

   Returns Result<{:by-community {community-id conductance-double}
                   :worst        {:community c :conductance v}
                   :best         {:community c :conductance v}}>."
  ([edges weight-fn labels]
   (conductance edges weight-fn labels nil))
  ([edges weight-fn labels _opts]
   (r/rescue (r/err :conductance/compute-failed)
     (let [{:keys [degree m]} (accumulate-graph edges weight-fn)
           total-vol (* 2.0 m)
           ;; cut(c) = edges with exactly one endpoint in c
           cut-by-c (reduce
                     (fn [acc {:keys [from to relation confidence]
                               :or {confidence 1.0}}]
                       (let [w  (* (or (weight-fn (norm-relation relation)) 0.0) confidence)
                             cf (get labels from)
                             ct (get labels to)]
                         (if (and (pos? w) cf ct (not= cf ct))
                           (-> acc
                               (update cf (fnil + 0.0) w)
                               (update ct (fnil + 0.0) w))
                           acc)))
                     {}
                     edges)
           ;; vol(c) = sum of degrees of nodes in c
           vol-by-c (reduce-kv
                     (fn [acc node c]
                       (update acc c (fnil + 0.0) (get degree node 0.0)))
                     {}
                     labels)
           phi-by-c (reduce-kv
                     (fn [acc c vol-c]
                       (let [cut-c    (get cut-by-c c 0.0)
                             vol-rest (- total-vol vol-c)
                             denom    (min vol-c vol-rest)]
                         (if (pos? denom)
                           (assoc acc c (double (/ cut-c denom)))
                           (assoc acc c 0.0))))
                     {}
                     vol-by-c)
           ranked (sort-by val phi-by-c)]
       (r/ok {:by-community phi-by-c
              :best  (when (seq ranked) (let [[c v] (first ranked)] {:community c :conductance v}))
              :worst (when (seq ranked) (let [[c v] (last  ranked)] {:community c :conductance v}))
              :m     m})))))

(m/=> conductance [:function
                   [:=> [:cat gs/Arcs gs/WeightFn gs/LabelMap] gs/ConductanceResult]
                   [:=> [:cat gs/Arcs gs/WeightFn gs/LabelMap gs/Opts] gs/ConductanceResult]])

(defn filter-by-conductance
  "Keep only communities with conductance ≤ threshold.

   Used to drop low-quality synth-* clusters from catchup KG-INSIGHTS
   (GAV2-X.3). Returns the surviving label map (nodes in dropped clusters
   are removed entirely)."
  [labels conductance-by-c threshold]
  (let [keep? (into #{}
                    (keep (fn [[c v]] (when (<= v threshold) c)))
                    conductance-by-c)]
    (reduce-kv
     (fn [acc node c]
       (if (keep? c) (assoc acc node c) acc))
     {}
     labels)))

(m/=> filter-by-conductance [:=> [:cat gs/LabelMap [:map-of :any :double] number?] gs/LabelMap])
