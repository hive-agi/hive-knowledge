;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.ppr-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def weights (adapters/make-default-weights))

(defn weight-of [rel] (p/-weight weights rel))

(def triangle
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "B" :to "C" :relation :depends-on :confidence 1.0}
   {:from "C" :to "A" :relation :implements :confidence 1.0}])

(def chain
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "B" :to "C" :relation :refines    :confidence 1.0}
   {:from "C" :to "D" :relation :refines    :confidence 1.0}])

(def with-cut
  [{:from "A" :to "B" :relation :refines     :confidence 1.0}
   {:from "B" :to "C" :relation :supersedes  :confidence 1.0}
   {:from "B" :to "D" :relation :depends-on  :confidence 1.0}])

(deftest scores-sum-to-one
  (testing "PPR distribution sums to ~1.0 over reachable nodes"
    (let [{:keys [ok]} (ppr/ppr triangle {"A" 1.0} weight-of)
          total       (reduce + (vals (:scores ok)))]
      (is (< (Math/abs (- total 1.0)) 1e-3)
          (str "Scores should sum to 1, got " total)))))

(deftest deterministic
  (testing "Identical inputs produce identical outputs"
    (let [r1 (ppr/ppr triangle {"A" 1.0} weight-of {:max-iter 30})
          r2 (ppr/ppr triangle {"A" 1.0} weight-of {:max-iter 30})]
      (is (= (:ok r1) (:ok r2))))))

(deftest empty-seeds-is-error
  (testing "Empty seeds returns :empty-seeds error"
    (is (= :empty-seeds (:error (ppr/ppr triangle {} weight-of))))))

(deftest cuts-block-traversal
  (testing "Supersedes/contradicts edges do not propagate mass"
    (let [{:keys [ok]} (ppr/ppr with-cut {"A" 1.0} weight-of {:max-iter 50 :tol 1e-9})
          scores       (:scores ok)]
      (is (contains? scores "B"))
      (is (contains? scores "D"))
      (is (or (not (contains? scores "C"))
              (< (get scores "C" 0.0) 1e-6))
          (str "C should not receive mass through cut edge, got "
               (get scores "C"))))))

(deftest seed-mass-bias-high-alpha
  (testing "PPR with high restart concentrates mass on the seed (chain monotonic)"
    (let [{:keys [ok]} (ppr/ppr chain {"A" 1.0} weight-of {:alpha 0.7})
          {:keys [scores]} ok]
      (is (>= (get scores "A" 0.0) (get scores "B" 0.0))
          "A (seed) should outrank B at high alpha")
      (is (>= (get scores "B" 0.0) (get scores "C" 0.0))
          "B should outrank C")
      (is (>= (get scores "C" 0.0) (get scores "D" 0.0))
          "C should outrank D"))))

(deftest seed-vs-distant
  (testing "Even at low alpha, seed still outranks the most distant node"
    (let [{:keys [ok]} (ppr/ppr chain {"A" 1.0} weight-of)
          {:keys [scores]} ok]
      (is (>= (get scores "A" 0.0) (get scores "D" 0.0))
          "Seed should outrank the most distant node"))))

(deftest convergence-flag
  (testing "Easy fixtures converge within max-iter"
    (let [r (ppr/ppr triangle {"A" 1.0} weight-of {:max-iter 100 :tol 1e-9})]
      (is (true? (:converged? (:ok r)))
          "Triangle should converge"))))

(deftest two-seeds-distribute
  (testing "Multiple seeds blend into the personalization vector"
    (let [{:keys [ok]} (ppr/ppr triangle {"A" 1.0 "C" 1.0} weight-of {:alpha 0.7})
          scores       (:scores ok)]
      (is (pos? (get scores "A" 0.0)))
      (is (pos? (get scores "C" 0.0)))
      (is (>= (get scores "A" 0.0) (get scores "B" 0.0))
          "Seeded nodes should outrank non-seeded"))))
