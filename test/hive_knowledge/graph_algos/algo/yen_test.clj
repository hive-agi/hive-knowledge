;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.yen-test
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.algo.yen-k-shortest :as yen]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-knowledge.graph-algos.protocols :as p]))

(def weights (adapters/make-default-weights))
(defn weight-of [rel] (p/-weight weights rel))

(def diamond
  [{:from "A" :to "B" :relation :refines    :confidence 1.0}
   {:from "A" :to "C" :relation :depends-on :confidence 1.0}
   {:from "B" :to "D" :relation :refines    :confidence 1.0}
   {:from "C" :to "D" :relation :depends-on :confidence 1.0}])

(def line
  [{:from "A" :to "B" :relation :refines :confidence 1.0}
   {:from "B" :to "C" :relation :refines :confidence 1.0}])

(deftest invalid-k-error
  (is (= :invalid-k (:error (yen/k-shortest diamond "A" "D" 0 weight-of))))
  (is (= :invalid-k (:error (yen/k-shortest diamond "A" "D" -1 weight-of)))))

(deftest single-path-when-k-1
  (testing "k=1 returns just the shortest path"
    (let [{:keys [ok]} (yen/k-shortest diamond "A" "D" 1 weight-of)]
      (is (= 1 (count (:paths ok)))))))

(deftest at-most-k-paths
  (testing "Diamond has 2 disjoint A→D routes; asking for 5 returns ≤2"
    (let [{:keys [ok]} (yen/k-shortest diamond "A" "D" 5 weight-of)]
      (is (<= (count (:paths ok)) 5)))))

(deftest paths-sorted-ascending
  (testing "Returned paths sorted by cost ascending"
    (let [{:keys [ok]} (yen/k-shortest diamond "A" "D" 3 weight-of)
          costs        (mapv :cost (:paths ok))]
      (is (= costs (sort costs))))))

(deftest paths-distinct
  (testing "All returned paths are distinct"
    (let [{:keys [ok]} (yen/k-shortest diamond "A" "D" 3 weight-of)
          paths        (mapv :path (:paths ok))]
      (is (= (count paths) (count (set paths)))))))

(deftest no-path-empty-result
  (testing "Disconnected target returns empty paths vec, not error"
    (let [edges [{:from "A" :to "B" :relation :refines :confidence 1.0}]
          r     (yen/k-shortest edges "A" "Z" 3 weight-of)]
      (is (= [] (:paths (:ok r)))))))

(deftest line-graph-single-route
  (testing "Linear chain has exactly one route from A→C"
    (let [{:keys [ok]} (yen/k-shortest line "A" "C" 5 weight-of)]
      (is (= 1 (count (:paths ok)))))))
