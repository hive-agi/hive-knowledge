;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.link-eval
  "Hold-out evaluation for link predictors: the baseline a GraphSAGE (or any
   learned) predictor has to beat.

     edges --holdout-split--> {:train :test}
     test edges = positives, negative-pairs = sampled non-edges
     score each pair on the TRAIN graph only --roc-auc--> AUC

   Pure and seeded: the same edges, fraction and seed give the same split,
   the same negatives and the same AUC, whatever the input order."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.algo.link-prediction :as lp]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(defn roc-auc
  "Area under the ROC curve as the Mann-Whitney statistic: the probability a
   random positive outscores a random negative, ties counting one half.
   nil when either side is empty (AUC is undefined there)."
  [pos-scores neg-scores]
  (let [pos (mapv double pos-scores)
        neg (mapv double neg-scores)]
    (when (and (seq pos) (seq neg))
      (/ (reduce + (for [p pos n neg]
                     (cond (> p n) 1.0 (= p n) 0.5 :else 0.0)))
         (* (count pos) (count neg))))))

(m/=> roc-auc [:=> [:cat [:sequential number?] [:sequential number?]]
               [:maybe :double]])

(defn- stable-order
  [xs]
  (vec (sort-by pr-str (distinct xs))))

(defn- seeded-shuffle
  [xs seed]
  (let [al (java.util.ArrayList. ^java.util.Collection xs)]
    (java.util.Collections/shuffle al (java.util.Random. (long seed)))
    (vec al)))

(defn holdout-split
  "Partition distinct `edges` into {:train :test}, `test-frac` of them (rounded,
   at least one) held out, chosen by `seed`. test-frac must be in (0, 1)."
  [edges test-frac seed]
  (when-not (and (number? test-frac) (< 0.0 (double test-frac) 1.0))
    (throw (ex-info "test-frac must be in (0, 1)" {:test-frac test-frac})))
  (let [shuffled (seeded-shuffle (stable-order edges) seed)
        k (max 1 (Math/round (* (double test-frac) (count shuffled))))]
    {:test (vec (take k shuffled))
     :train (vec (drop k shuffled))}))

(m/=> holdout-split [:=> [:cat gs/Arcs number? :int]
                     [:map [:train gs/Arcs] [:test gs/Arcs]]])

(defn negative-pairs
  "Up to `n` distinct node pairs [a b] (a sorts before b) that are not an edge
   of `edges` in either direction, drawn by `seed` from the edges' nodes.
   Rejection sampling with a bounded number of draws, so a dense graph may
   answer fewer than n."
  [edges n seed]
  (let [nodes (stable-order (mapcat (juxt :from :to) edges))
        present (into #{} (mapcat (fn [{:keys [from to]}] [[from to] [to from]])) edges)
        v (count nodes)
        rng (java.util.Random. (long seed))]
    (if (< v 2)
      []
      (loop [acc [] seen #{} draws 0]
        (if (or (= n (count acc)) (>= draws (* 100 (max 1 n))))
          acc
          (let [a (nodes (.nextInt rng v))
                b (nodes (.nextInt rng v))
                pair (if (neg? (compare (pr-str a) (pr-str b))) [a b] [b a])]
            (if (or (= a b) (present pair) (seen pair))
              (recur acc seen (inc draws))
              (recur (conj acc pair) (conj seen pair) (inc draws)))))))))

(m/=> negative-pairs [:=> [:cat gs/Arcs nat-int? :int] [:vector [:tuple :any :any]]])

(defn- heuristic-score
  "Score of the pair [u v] under link-prediction's `score` on the train graph;
   0.0 when the heuristic has no candidate there (no common neighbour)."
  [train weight-fn score [u v]]
  (let [res (lp/predict-for-node train weight-fn u {:limit Integer/MAX_VALUE :score score})]
    (or (some (fn [c] (when (= v (:to c)) (double (get c score))))
              (get-in res [:ok :candidates]))
        0.0)))

(defn evaluate
  "Hold out `test-frac` of `edges`, score held-out edges against as many
   sampled non-edges with link-prediction heuristic `score` computed on the
   remaining edges, and report the ROC-AUC.

   opts: :test-frac (default 0.1), :seed (default 0),
         :score :jaccard | :adamic-adar | :preferential-attachment (default :jaccard).
   Returns Result<{:auc :positives :negatives :score :seed}>."
  [edges weight-fn {:keys [test-frac seed score]
                    :or {test-frac 0.1 seed 0 score :jaccard}}]
  (r/rescue (r/err :link-eval/failed)
    (let [{:keys [train test]} (holdout-split edges test-frac seed)
          negs (negative-pairs edges (count test) seed)
          score-of (partial heuristic-score train weight-fn score)
          auc (roc-auc (map (comp score-of (juxt :from :to)) test)
                       (map score-of negs))]
      (if auc
        (r/ok {:auc auc :positives (count test) :negatives (count negs)
               :score score :seed seed})
        (r/err :link-eval/no-negatives {:positives (count test) :negatives 0})))))

(m/=> evaluate [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] :map])
