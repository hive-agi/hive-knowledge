;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.dijkstra-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.dijkstra :as dijk]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def weights (adapters/make-default-weights))
(defn weight-of [rel] (p/-weight weights rel))

(def line
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "B" :to "C" :relation :refines    :confidence 1.0}
   {:from "C" :to "D" :relation :refines    :confidence 1.0}])

(def diamond
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}
   {:from "B" :to "D" :relation :refines    :confidence 1.0}
   {:from "C" :to "D" :relation :depends-on :confidence 1.0}])

(def cut-graph
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "B" :to "C" :relation :supersedes :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}])

(deftest self-path-is-empty
  (testing "from == to returns empty path with cost 0"
    (let [{:keys [ok]} (dijk/shortest-path line "A" "A" weight-of)]
      (is (= [] (:path ok)))
      (is (zero? (:cost ok))))))

(deftest finds-direct-path
  (testing "Direct edge yields single-step path"
    (let [{:keys [ok]} (dijk/shortest-path line "A" "B" weight-of)]
      (is (= 1 (count (:path ok))))
      (let [[from rel to] (first (:path ok))]
        (is (= "A" from))
        (is (= "B" to))
        (is (= :refines rel))))))

(deftest finds-multi-hop-path
  (testing "Multi-hop traversal returns labeled tuples"
    (let [{:keys [ok]} (dijk/shortest-path line "A" "D" weight-of)]
      (is (= 3 (count (:path ok))))
      (is (= ["A" "B" "C" "D"]
             (concat [(first (first (:path ok)))]
                     (mapv #(nth % 2) (:path ok))))))))

(deftest prefers-cheaper-relation
  (testing "Diamond — prefers the higher-weight (cheaper) edge first"
    (let [{:keys [ok]} (dijk/shortest-path diamond "A" "D" weight-of)
          first-rel (second (first (:path ok)))]
      ;; refines weight 1.0 < depends-on weight 0.8, so cost via :refines is smaller
      (is (= :refines first-rel)
          "Should pick the higher-weight (lower-cost) edge"))))

(deftest cuts-not-traversed
  (testing "Supersedes edges are excluded — fall back to direct edge"
    (let [{:keys [ok]} (dijk/shortest-path cut-graph "A" "C" weight-of)
          rels (mapv second (:path ok))]
      (is (not (some #{:supersedes} rels))
          "Path must not contain :supersedes edges"))))

(deftest no-path-returns-error
  (testing "Disconnected target returns :no-path"
    (let [edges [{:from "A" :to "B" :relation :refines :confidence 1.0}]
          r     (dijk/shortest-path edges "A" "Z" weight-of)]
      (is (= :no-path (:error r))))))

(deftest triangle-inequality
  (testing "Direct path cost ≤ sum of two-hop path costs"
    (let [{ab :ok} (dijk/shortest-path diamond "A" "B" weight-of)
          {bd :ok} (dijk/shortest-path diamond "B" "D" weight-of)
          {ad :ok} (dijk/shortest-path diamond "A" "D" weight-of)]
      (is (<= (:cost ad) (+ (:cost ab) (:cost bd)) )
          "Direct A→D should be cheaper or equal to A→B + B→D"))))
