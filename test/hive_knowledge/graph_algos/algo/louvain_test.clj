;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.louvain-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.louvain :as louvain]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def weights (adapters/make-default-weights))
(defn weight-of [rel] (p/-weight weights rel))

(def two-cluster
  "Two dense triangles linked by one weak bridge.
   Cluster 1: A-B-C (refines/refines/refines)
   Cluster 2: D-E-F (refines/refines/refines)
   Bridge:    C-D (co-accessed, weakest weight)"
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "C" :to "A" :relation :refines :confidence 1.0}
   {:from "D" :to "E" :relation :refines :confidence 1.0}
   {:from "E" :to "F" :relation :refines :confidence 1.0}
   {:from "F" :to "D" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :co-accessed :confidence 0.3}])

(def empty-graph [])

(deftest empty-graph-empty-result
  (testing "Empty edge list returns empty labels"
    (let [{:keys [ok]} (louvain/detect-communities empty-graph weight-of)]
      (is (= {} (:labels ok)))
      (is (zero? (:communities ok)))
      (is (zero? (:modularity ok))))))

(deftest detects-two-clusters
  (testing "Two-cluster fixture finds at least 2 communities"
    (let [{:keys [ok]} (louvain/detect-communities two-cluster weight-of)
          {:keys [labels communities]} ok]
      (is (>= communities 2)
          "Should detect at least 2 communities")
      (is (= (get labels "A") (get labels "B"))
          "A and B should share a community")
      (is (= (get labels "D") (get labels "E"))
          "D and E should share a community")
      (is (not= (get labels "A") (get labels "D"))
          "A and D should be in different communities"))))

(deftest deterministic
  (testing "Idempotent: same edges produce same labels"
    (let [r1 (louvain/detect-communities two-cluster weight-of)
          r2 (louvain/detect-communities two-cluster weight-of)]
      (is (= (:labels (:ok r1)) (:labels (:ok r2)))))))

(deftest modularity-non-negative
  (testing "Final modularity ≥ 0 on connected graph"
    (let [{:keys [ok]} (louvain/detect-communities two-cluster weight-of)]
      (is (>= (:modularity ok) 0.0)))))
