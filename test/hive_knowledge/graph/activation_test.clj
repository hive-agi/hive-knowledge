;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.activation-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph.activation :as act]))

;; =============================================================================
;; Test Fixtures — Hand-built Graphs
;; =============================================================================

(def simple-edges
  "A → B → C linear chain with implements relation."
  [{:from "A" :to "B" :relation :implements :confidence 1.0}
   {:from "B" :to "C" :relation :implements :confidence 1.0}])

(def triangle-edges
  "A — B — C — A triangle."
  [{:from "A" :to "B" :relation :implements :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 0.8}
   {:from "C" :to "A" :relation :depends-on :confidence 0.7}])

(def star-edges
  "Hub H connected to S1, S2, S3, S4."
  [{:from "H" :to "S1" :relation :implements :confidence 1.0}
   {:from "H" :to "S2" :relation :implements :confidence 1.0}
   {:from "H" :to "S3" :relation :refines :confidence 0.8}
   {:from "H" :to "S4" :relation :depends-on :confidence 0.6}])

(def disconnected-edges
  "Two components: A-B and C-D."
  [{:from "A" :to "B" :relation :implements :confidence 1.0}
   {:from "C" :to "D" :relation :implements :confidence 1.0}])

;; =============================================================================
;; relation-weight tests
;; =============================================================================

(deftest relation-weight-test
  (testing "known relations return expected weights"
    (is (= 1.0 (act/relation-weight :implements)))
    (is (= 0.8 (act/relation-weight :refines)))
    (is (= 0.7 (act/relation-weight :depends-on)))
    (is (= 0.5 (act/relation-weight :derived-from)))
    (is (= 0.2 (act/relation-weight :co-accessed))))

  (testing "unknown relation returns default weight"
    (is (= 0.3 (act/relation-weight :unknown)))
    (is (= 0.3 (act/relation-weight :foo-bar)))))

;; =============================================================================
;; build-weighted-adjacency tests
;; =============================================================================

(deftest build-weighted-adjacency-test
  (testing "linear chain produces bidirectional adjacency"
    (let [adj (act/build-weighted-adjacency simple-edges)]
      (is (contains? adj "A"))
      (is (contains? adj "B"))
      (is (contains? adj "C"))
      ;; A should have B as neighbor
      (is (some #(= "B" (:target %)) (get adj "A")))
      ;; B should have both A and C
      (is (= 2 (count (get adj "B"))))
      ;; C should have B as neighbor
      (is (some #(= "B" (:target %)) (get adj "C")))))

  (testing "edge weight = relation-weight * confidence"
    (let [adj (act/build-weighted-adjacency
               [{:from "X" :to "Y" :relation :implements :confidence 0.5}])
          x-neighbors (get adj "X")]
      (is (= 1 (count x-neighbors)))
      ;; implements=1.0 * 0.5 = 0.5
      (is (== 0.5 (:weight (first x-neighbors))))))

  (testing "handles kg-edge/ prefixed keys"
    (let [adj (act/build-weighted-adjacency
               [{:kg-edge/from "P" :kg-edge/to "Q"
                 :kg-edge/relation :refines :kg-edge/confidence 0.9}])]
      (is (contains? adj "P"))
      (is (contains? adj "Q")))))

;; =============================================================================
;; activate tests
;; =============================================================================

(deftest activate-basic-test
  (testing "seed node retains high activation"
    (let [adj (act/build-weighted-adjacency simple-edges)
          result (act/activate adj {"A" 1.0})]
      (is (contains? result "A"))
      (is (>= (get result "A") 0.1))))

  (testing "activation propagates through edges"
    (let [adj (act/build-weighted-adjacency simple-edges)
          result (act/activate adj {"A" 1.0} {:min-activation 0.01})]
      ;; B should get some activation from A
      (is (contains? result "B"))
      (is (pos? (get result "B" 0.0)))))

  (testing "empty seeds returns empty map"
    (let [adj (act/build-weighted-adjacency simple-edges)
          result (act/activate adj {})]
      (is (empty? result)))))

(deftest activate-damping-test
  (testing "deeper nodes get less activation"
    (let [adj (act/build-weighted-adjacency simple-edges)
          result (act/activate adj {"A" 1.0} {:min-activation 0.01 :damping 0.85})]
      ;; A > B > C in activation
      (is (> (get result "A" 0.0) (get result "B" 0.0)))
      (when (contains? result "C")
        (is (> (get result "B" 0.0) (get result "C" 0.0))))))

  (testing "higher damping retains more activation at depth"
    (let [adj (act/build-weighted-adjacency simple-edges)
          high-damp (act/activate adj {"A" 1.0} {:damping 0.95 :min-activation 0.01})
          low-damp  (act/activate adj {"A" 1.0} {:damping 0.5 :min-activation 0.01})]
      ;; With higher damping, B should have higher activation
      (is (>= (get high-damp "B" 0.0) (get low-damp "B" 0.0))))))

(deftest activate-max-nodes-test
  (testing "max-nodes caps result size"
    (let [;; Build a larger graph
          edges (for [i (range 20)]
                  {:from "hub" :to (str "n" i) :relation :implements :confidence 1.0})
          adj (act/build-weighted-adjacency edges)
          result (act/activate adj {"hub" 1.0} {:max-nodes 5 :min-activation 0.01})]
      (is (<= (count result) 5)))))

(deftest activate-disconnected-test
  (testing "activation doesn't cross disconnected components"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          result (act/activate adj {"A" 1.0} {:min-activation 0.01})]
      ;; A and B activated, C and D should not be
      (is (contains? result "A"))
      (is (not (contains? result "C")))
      (is (not (contains? result "D"))))))

;; =============================================================================
;; threshold-subgraph tests
;; =============================================================================

(deftest threshold-subgraph-test
  (testing "filters below min-score"
    (let [result (act/threshold-subgraph {"A" 0.9 "B" 0.5 "C" 0.05} 0.1)]
      (is (contains? result "A"))
      (is (contains? result "B"))
      (is (not (contains? result "C")))))

  (testing "caps at max-nodes"
    (let [result (act/threshold-subgraph {"A" 0.9 "B" 0.5 "C" 0.3} 0.1 2)]
      (is (= 2 (count result)))
      ;; Should keep the highest scoring
      (is (contains? result "A"))
      (is (contains? result "B"))))

  (testing "empty input returns empty map"
    (is (empty? (act/threshold-subgraph {} 0.1)))))

;; =============================================================================
;; label-propagation tests
;; =============================================================================

(deftest label-propagation-test
  (testing "disconnected nodes form separate clusters"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          labels (act/label-propagation adj #{"A" "B" "C" "D"})]
      ;; A and B should share a label
      (is (= (get labels "A") (get labels "B")))
      ;; C and D should share a label
      (is (= (get labels "C") (get labels "D")))
      ;; The two clusters should have different labels
      (is (not= (get labels "A") (get labels "C")))))

  (testing "fully connected triangle converges to single cluster"
    (let [adj (act/build-weighted-adjacency triangle-edges)
          labels (act/label-propagation adj #{"A" "B" "C"})]
      ;; All should converge to same label
      (is (= (get labels "A") (get labels "B") (get labels "C"))))))

;; =============================================================================
;; group-clusters tests
;; =============================================================================

(deftest group-clusters-test
  (testing "groups activated nodes into clusters"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          activation {"A" 0.9 "B" 0.7 "C" 0.8 "D" 0.6}
          clusters (act/group-clusters adj activation)]
      (is (= 2 (count clusters)))
      ;; Each cluster should have 2 nodes
      (is (every? #(= 2 (:size %)) clusters)))))

(deftest group-clusters-by-scope-test
  (testing "shards clusters by scope and tags each cluster"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          activation  {"A" 0.9 "B" 0.7 "C" 0.8 "D" 0.6}
          node->scope {"A" "scope-x" "B" "scope-x"
                       "C" "scope-y" "D" "scope-y"}
          clusters (act/group-clusters-by-scope adj activation node->scope)]
      (is (= 2 (count clusters)))
      (is (every? :scope clusters))
      (is (= #{"scope-x" "scope-y"} (set (map :scope clusters))))
      (is (every? #(= 2 (:size %)) clusters))))

  (testing "nodes without scope land in :unscoped shard"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          activation  {"A" 0.9 "B" 0.7 "C" 0.8 "D" 0.6}
          node->scope {"A" "scope-x" "B" "scope-x"}
          clusters (act/group-clusters-by-scope adj activation node->scope)]
      (is (= #{"scope-x" :unscoped} (set (map :scope clusters))))))

  (testing "single-scope input produces single shard"
    (let [adj (act/build-weighted-adjacency disconnected-edges)
          activation  {"A" 0.9 "B" 0.7 "C" 0.8 "D" 0.6}
          node->scope {"A" "s" "B" "s" "C" "s" "D" "s"}
          clusters (act/group-clusters-by-scope adj activation node->scope)]
      (is (every? #(= "s" (:scope %)) clusters))
      (is (= 4 (transduce (map :size) + clusters))))))

;; =============================================================================
;; extract-active-edges tests
;; =============================================================================

(deftest extract-active-edges-test
  (testing "returns only edges where both endpoints are active"
    (let [activation {"A" 0.9 "B" 0.7}
          active-edges (act/extract-active-edges simple-edges activation)]
      ;; Only A-B edge should be included, not B-C
      (is (= 1 (count active-edges)))
      (let [e (first active-edges)]
        (is (= "A" (:from e)))
        (is (= "B" (:to e))))))

  (testing "annotates edges with activation scores"
    (let [activation {"A" 0.9 "B" 0.7}
          active-edges (act/extract-active-edges simple-edges activation)]
      (when (seq active-edges)
        (let [e (first active-edges)]
          (is (== 0.9 (:activation-from e)))
          (is (== 0.7 (:activation-to e)))))))

  (testing "empty activation returns no edges"
    (is (empty? (act/extract-active-edges simple-edges {})))))
