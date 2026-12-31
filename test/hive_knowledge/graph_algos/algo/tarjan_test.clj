;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.tarjan-test
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.set :as set]
            [hive-knowledge.graph-algos.algo.tarjan :as tarjan]))

(def acyclic
  [{:from "A" :to "B"}
   {:from "B" :to "C"}
   {:from "C" :to "D"}])

(def with-cycle
  [{:from "A" :to "B"}
   {:from "B" :to "C"}
   {:from "C" :to "A"}
   {:from "D" :to "E"}])

(def double-cycle
  [{:from "A" :to "B"} {:from "B" :to "A"}
   {:from "C" :to "D"} {:from "D" :to "C"}])

(deftest acyclic-each-node-own-scc
  (testing "DAG → each node is its own SCC"
    (let [{:keys [ok]} (tarjan/strongly-connected-components acyclic)]
      (is (= 4 (count (:components ok))))
      (is (every? #(= 1 (count %)) (:components ok))))))

(deftest detects-triangle-cycle
  (testing "Triangle A→B→C→A merges into one SCC"
    (let [{:keys [ok]} (tarjan/strongly-connected-components with-cycle)
          big          (filter #(>= (count %) 2) (:components ok))]
      (is (= 1 (count big)))
      (is (= #{"A" "B" "C"} (first big))))))

(deftest cycles-among-filters
  (testing "cycles-among returns only SCCs of size ≥ 2"
    (let [{:keys [ok]} (tarjan/cycles-among double-cycle)]
      (is (= 2 (count (:cycles ok))))
      (is (every? #(= 2 (count %)) (:cycles ok))))))

(deftest sccs-partition-graph
  (testing "Components partition node-set (cover + disjoint)"
    (let [edges with-cycle
          all-nodes (set (mapcat (juxt :from :to) edges))
          {:keys [ok]} (tarjan/strongly-connected-components edges)
          components (:components ok)
          covered    (apply set/union components)
          ;; Disjoint check: pairwise intersection empty
          pairs      (for [a components b components :when (not= a b)]
                       (set/intersection a b))]
      (is (= all-nodes covered)
          "Components must cover every node")
      (is (every? empty? pairs)
          "Components must be pairwise disjoint"))))

(deftest empty-edges-empty-result
  (let [{:keys [ok]} (tarjan/strongly-connected-components [])]
    (is (= 0 (count (:components ok))))))
