;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.rwr-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.rwr :as rwr]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def weights (adapters/make-default-weights))
(defn weight-of [rel] (p/-weight weights rel))

(def triangle
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "B" :to "C" :relation :depends-on :confidence 1.0}
   {:from "C" :to "A" :relation :implements :confidence 1.0}])

(def chain
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :refines :confidence 1.0}])

(deftest missing-seed-error
  (is (= :missing-seed (:error (rwr/rwr triangle nil weight-of)))))

(deftest converges-fast-on-triangle
  (testing "RWR on dense graph converges in well under 50 iterations"
    (let [{:keys [ok]} (rwr/rwr triangle "A" weight-of)]
      (is (true? (:converged? ok)))
      (is (< (:iters ok) 50)))))

(deftest converges-on-chain
  (testing "RWR on linear chain converges within default 100 iters"
    (let [{:keys [ok]} (rwr/rwr chain "A" weight-of)]
      (is (true? (:converged? ok))))))

(deftest scores-sum-to-one
  (testing "Distribution sums to ~1.0"
    (let [{:keys [ok]} (rwr/rwr triangle "A" weight-of)
          total       (reduce + (vals (:scores ok)))]
      (is (< (Math/abs (- total 1.0)) 1e-3)))))

(deftest seed-dominates
  (testing "With default α=0.2, seed has highest mass on chain"
    (let [{:keys [ok]} (rwr/rwr chain "A" weight-of)
          {:keys [scores]} ok]
      (is (>= (get scores "A" 0.0) (get scores "D" 0.0))
          "Seed should outrank distant nodes"))))
