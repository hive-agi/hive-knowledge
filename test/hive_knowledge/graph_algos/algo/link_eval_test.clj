;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.link-eval-test
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-dsl.result :as r]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.graph-algos.algo.link-eval :as eval]))

(defn auc-contract
  "AUC of a perfect, a reversed and a constant ranker over generated scores."
  [{:keys [pos neg]}]
  (let [hi (map #(+ 10.0 %) pos)
        lo (map #(- -10.0 %) neg)]
    {:perfect (eval/roc-auc hi lo)
     :reversed (eval/roc-auc lo hi)
     :constant (eval/roc-auc (map (constantly 1.0) pos) (map (constantly 1.0) neg))}))

(deftrifecta roc-auc-bounds
  hive-knowledge.graph-algos.algo.link-eval-test/auc-contract
  {:cases {:one-each {:pos [0.5] :neg [0.5]}
           :uneven {:pos [1.0 2.0 3.0] :neg [0.1]}}
   :gen (gen/let [pos (gen/not-empty (gen/vector (gen/double* {:infinite? false :NaN? false :min 0 :max 5})))
                  neg (gen/not-empty (gen/vector (gen/double* {:infinite? false :NaN? false :min 0 :max 5})))]
          {:pos pos :neg neg})
   :pred (fn [{:keys [perfect reversed constant]}]
           (and (== 1.0 perfect) (== 0.0 reversed) (== 0.5 constant)))
   :num-tests 50
   :mutations [["perfect-is-half" (fn [_] {:perfect 0.5 :reversed 0.0 :constant 0.5})]
               ["ties-not-split" (fn [_] {:perfect 1.0 :reversed 0.0 :constant 0.0})]]
   :assert (fn []
             (is (== 1.0 (:perfect (auc-contract {:pos [1.0] :neg [2.0]}))))
             (is (== 0.75 (eval/roc-auc [2.0 1.0] [1.5 0.0])))
             (is (== 0.5 (:constant (auc-contract {:pos [1.0] :neg [2.0]})))))})

(deftest roc-auc-empty-side-is-undefined
  (is (nil? (eval/roc-auc [] [1.0])))
  (is (nil? (eval/roc-auc [1.0] []))))

(defn- edge [a b] {:from a :to b :relation :depends-on})

(def ^:private ring
  (vec (for [i (range 20)] (edge (str "n" i) (str "n" (mod (inc i) 20))))))

(deftest holdout-split-is-a-seeded-partition
  (let [{:keys [train test]} (eval/holdout-split ring 0.1 7)]
    (is (= 2 (count test)) "10% of 20 edges")
    (is (= (set ring) (into (set train) test)) "nothing lost")
    (is (empty? (filter (set test) train)) "disjoint")
    (is (= (eval/holdout-split ring 0.1 7) (eval/holdout-split (shuffle ring) 0.1 7))
        "input order does not matter, the seed does")
    (is (not= (:test (eval/holdout-split ring 0.5 7))
              (:test (eval/holdout-split ring 0.5 8))))))

(deftest holdout-split-rejects-bad-fraction
  (is (thrown? clojure.lang.ExceptionInfo (eval/holdout-split ring 0.0 1)))
  (is (thrown? clojure.lang.ExceptionInfo (eval/holdout-split ring 1.0 1))))

(deftest negative-pairs-are-seeded-non-edges
  (let [present (set (mapcat (fn [{:keys [from to]}] [[from to] [to from]]) ring))
        negs (eval/negative-pairs ring 15 3)]
    (is (= 15 (count negs)))
    (is (= 15 (count (set negs))) "distinct")
    (is (not-any? present negs))
    (is (not-any? (fn [[a b]] (= a b)) negs))
    (is (= negs (eval/negative-pairs ring 15 3)))))

(def ^:private two-cliques
  "Two 5-cliques joined by one bridge: common-neighbour heuristics should
   recover held-out intra-clique edges far better than chance."
  (let [clique (fn [p] (for [i (range 5) j (range 5) :when (< i j)]
                         (edge (str p i) (str p j))))]
    (vec (concat (clique "a") (clique "b") [(edge "a0" "b0")]))))

(deftest evaluate-scores-a-heuristic-on-held-out-edges
  (let [res (eval/evaluate two-cliques (constantly 1.0)
                           {:test-frac 0.2 :seed 11 :score :jaccard})]
    (is (r/ok? res))
    (let [{:keys [auc positives negatives score]} (:ok res)]
      (is (= :jaccard score))
      (is (= 4 positives))
      (is (= 4 negatives))
      (is (> auc 0.8) "held-out clique edges outrank random non-edges"))))
