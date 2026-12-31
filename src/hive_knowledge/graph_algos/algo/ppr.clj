;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.ppr
  "Personalized PageRank over a KG snapshot — pure calculation.

   Standard formulation:
     p_{t+1} = (1-α) M p_t + α s
   where M is column-stochastic edge-weight transition, s is the seed
   distribution (personalization vector), α is restart probability.

   Convergence: L1(p_{t+1} - p_t) < tol  OR  iter == max-iter.

   Edge filtering: weight==0 edges (cuts) drop out at adjacency build.
   Symmetric propagation: each undirected edge contributes both directions
   so connected nodes spread mass either way."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-alpha    0.15)
(def ^:const default-max-iter 50)
(def ^:const default-tol      1e-6)

(defn- norm-relation
  [rel]
  (cond (keyword? rel) rel
        (string? rel)  (keyword rel)
        :else          (keyword (str rel))))

(defn build-adjacency
  "Build column-stochastic adjacency: {from-id [{:to id :w prob} ...]}.

   weight-fn :: relation-kw -> non-negative weight; 0.0 means cut.
   Edges contribute symmetrically (both directions). Per-source weights
   are renormalized to sum to 1; isolated rows handled by the dangling-mass
   fallback in the main loop."
  [edges weight-fn]
  (let [contribs (mapcat (fn [{:keys [from to relation confidence]
                               :or {confidence 1.0}}]
                           (let [w (* (or (weight-fn (norm-relation relation)) 0.0)
                                      confidence)]
                             (when (pos? w)
                               [[from {:to to   :w w}]
                                [to   {:to from :w w}]])))
                         edges)
        grouped  (reduce (fn [acc [src e]]
                           (update acc src (fnil conj []) e))
                         {}
                         contribs)]
    (into {}
          (map (fn [[src es]]
                 (let [sum (reduce + (map :w es))]
                   [src (mapv (fn [e] (assoc e :w (/ (:w e) sum))) es)])))
          grouped)))

(m/=> build-adjacency [:=> [:cat gs/Arcs gs/WeightFn] [:map-of :any [:vector [:map [:to :any] [:w :double]]]]])

(defn- step
  "One PPR iteration: p_{t+1} = (1-α) M p_t + α s.

   Dangling mass (nodes with no out-edges) redistributes to seeds via the
   restart term, which is the standard PageRank dangling fix."
  [adjacency seeds alpha p]
  (let [restart       (into {} (map (fn [[k v]] [k (* alpha v)])) seeds)
        teleport      (- 1.0 alpha)
        propagated    (reduce-kv
                       (fn [acc src mass]
                         (let [es (get adjacency src)]
                           (if (empty? es)
                             (reduce-kv (fn [a sk sv] (update a sk (fnil + 0.0) (* mass sv)))
                                        acc seeds)
                             (reduce (fn [a {:keys [to w]}]
                                       (update a to (fnil + 0.0) (* mass w)))
                                     acc
                                     es))))
                       {}
                       p)
        scaled        (into {} (map (fn [[k v]] [k (* teleport v)])) propagated)]
    (reduce-kv (fn [acc k v] (update acc k (fnil + 0.0) v))
               scaled
               restart)))

(defn- l1-diff
  [a b]
  (let [keys (into #{} cat [(keys a) (keys b)])]
    (reduce (fn [s k]
              (+ s (Math/abs (double (- (get a k 0.0) (get b k 0.0))))))
            0.0
            keys)))

(defn- normalize-seeds
  "Seeds normalized to a distribution. Empty seeds → err."
  [seeds]
  (let [sum (reduce + (vals seeds))]
    (cond
      (empty? seeds) (r/err :empty-seeds)
      (zero? sum)    (r/err :zero-seed-mass)
      :else          (r/ok (into {} (map (fn [[k v]] [k (/ v sum)])) seeds)))))

(defn ppr
  "Compute Personalized PageRank.

   edges     - seq of {:from :to :relation :confidence}
   seeds     - {node-id mass} (will be normalized)
   weight-fn - relation-kw -> weight in [0.0, 1.0]; 0.0 cuts the edge
   opts      - {:alpha 0.15 :max-iter 50 :tol 1e-6}

   Returns Result<{:scores {id score} :iters int :converged? bool}>."
  ([edges seeds weight-fn]
   (ppr edges seeds weight-fn nil))
  ([edges seeds weight-fn {:keys [alpha max-iter tol]
                           :or {alpha    default-alpha
                                max-iter default-max-iter
                                tol      default-tol}}]
   (let [seeds-r (normalize-seeds seeds)]
     (if (r/err? seeds-r)
       seeds-r
       (let [seeds*    (:ok seeds-r)
             adjacency (build-adjacency edges weight-fn)]
         (loop [p     seeds*
                iter  0]
           (if (>= iter max-iter)
             (r/ok {:scores p :iters iter :converged? false})
             (let [next-p (step adjacency seeds* alpha p)
                   delta  (l1-diff next-p p)]
               (if (< delta tol)
                 (r/ok {:scores next-p :iters (inc iter) :converged? true})
                 (recur next-p (inc iter)))))))))))

(m/=> ppr [:function
           [:=> [:cat gs/Arcs [:map-of :any number?] gs/WeightFn] gs/ScoresResult]
           [:=> [:cat gs/Arcs [:map-of :any number?] gs/WeightFn gs/Opts] gs/ScoresResult]])
