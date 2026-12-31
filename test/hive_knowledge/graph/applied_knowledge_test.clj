;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.applied-knowledge-test
  "Tests for applied-knowledge-score (B3).

   Verifies:
   - Content with file paths scores higher than pure text
   - Score range is 0.0-1.0
   - Codebase references detected correctly"
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [hive-knowledge.graph.similarity :as sim]))

;; Use DataScript for fast in-memory tests
(use-fixtures :each fixtures/datascript-fixture)

;; =============================================================================
;; Content with file paths → higher score
;; =============================================================================

(deftest applied-score-with-file-paths-test
  (testing "Content referencing src/ paths scores > 0"
    (let [score (sim/applied-knowledge-score
                 "nonexistent-node"
                 "Apply this pattern in src/hive_knowledge/graph/navigate.clj")]
      (is (> score 0.0))
      (is (<= score 1.0))))

  (testing "Content with .clj extension scores > 0"
    (let [score (sim/applied-knowledge-score
                 "nonexistent-node"
                 "See the implementation in core.clj for details")]
      (is (> score 0.0))))

  (testing "Content with defn scores > 0"
    (let [score (sim/applied-knowledge-score
                 "nonexistent-node"
                 "defn handle-explore implements the explore pattern")]
      (is (> score 0.0)))))

;; =============================================================================
;; Pure text → score 0.0
;; =============================================================================

(deftest applied-score-pure-text-test
  (testing "Pure conceptual text with no file references scores 0"
    (let [score (sim/applied-knowledge-score
                 "nonexistent-node"
                 "Domain-Driven Design emphasizes ubiquitous language")]
      (is (= 0.0 score))))

  (testing "Empty content scores 0"
    (let [score (sim/applied-knowledge-score "nonexistent-node" "")]
      (is (= 0.0 score)))))

;; =============================================================================
;; Score range: always 0.0-1.0
;; =============================================================================

(def gen-content
  (gen/one-of
   [(gen/return "Use src/core.clj and defn handle-explore for implementation")
    (gen/return "Abstract principle of least surprise")
    (gen/return "")
    (gen/not-empty gen/string-alphanumeric)]))

(defspec applied-score-in-range 100
  (prop/for-all [content gen-content]
    (let [score (sim/applied-knowledge-score "test-node" content)]
      (and (>= score 0.0)
           (<= score 1.0)))))
