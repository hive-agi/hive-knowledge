;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.walks-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.walks :as walks]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]))

(def weights (adapters/make-default-weights))
(defn weight-of [rel] (p/-weight weights rel))

(def two-cluster
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}
   {:from "C" :to "A" :relation :refines :confidence 1.0}
   {:from "D" :to "E" :relation :refines :confidence 1.0}
   {:from "E" :to "F" :relation :refines :confidence 1.0}
   {:from "F" :to "D" :relation :refines :confidence 1.0}
   {:from "C" :to "D" :relation :co-accessed :confidence 0.3}])

(deftest uniform-deterministic
  (testing "p=q=1 corpus is deterministic under a fixed seed"
    (let [o1 (:ok (walks/generate-corpus two-cluster weight-of {:seed 7 :walks-per-node 3 :walk-length 8}))
          o2 (:ok (walks/generate-corpus two-cluster weight-of {:seed 7 :walks-per-node 3 :walk-length 8}))]
      (is (some? o1))
      (is (= (:corpus o1) (:corpus o2))))))

(deftest biased-differs-from-uniform
  (testing "p/q second-order bias diverges from uniform DeepWalk for the same seed"
    (let [uni (:ok (walks/generate-corpus two-cluster weight-of {:seed 7 :walks-per-node 5 :walk-length 12 :p 1.0 :q 1.0}))
          bia (:ok (walks/generate-corpus two-cluster weight-of {:seed 7 :walks-per-node 5 :walk-length 12 :p 0.25 :q 4.0}))]
      (is (some? uni))
      (is (some? bia))
      (is (= 1.0 (:p uni)))
      (is (= 0.25 (:p bia)) "opts echoes the return parameter p")
      (is (not= (:corpus uni) (:corpus bia))
          "biased sampling must change the corpus"))))

(deftest invalid-bias-rejected
  (testing "non-positive p or q yields :walks/invalid-bias"
    (is (r/err? (walks/generate-corpus two-cluster weight-of {:p -1.0})))
    (is (r/err? (walks/generate-corpus two-cluster weight-of {:q 0.0})))))
