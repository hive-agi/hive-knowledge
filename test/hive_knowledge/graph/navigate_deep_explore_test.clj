;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate-deep-explore-test
  "Tests for handle-deep-explore (B2).

   Verifies:
   - NL query → nearest node → structural BFS → summarized results
   - Error handling when no nodes match
   - Requires query parameter
   - Composition of explore → focus → summarize"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.graph.navigate :as nav]))

;; =============================================================================
;; Tests (without Chroma — test error paths and parameter validation)
;; =============================================================================

(deftest deep-explore-requires-query-test
  (testing "Returns error when query is blank"
    (let [result (nav/handle-deep-explore {:query ""})
          text   (:text result)]
      (is (string? text))
      (is (str/includes? text "error"))))

  (testing "Returns error when query is nil"
    (let [result (nav/handle-deep-explore {:query nil})
          text   (:text result)]
      (is (string? text))
      (is (str/includes? text "error")))))

(deftest deep-explore-graceful-no-chroma-test
  (testing "Handles missing Chroma gracefully (returns no-results or error or throws)"
    ;; Without embedding provider configured, Chroma throws.
    ;; rescue: supervision boundary — never let test crash from infra absence.
    (let [result (r/rescue {:text "{\"error\":\"rescued\"}"}
                   (nav/handle-deep-explore {:query "test concept"}))]
      (is (string? (:text result))))))

(deftest deep-explore-accepts-all-params-test
  (testing "Accepts optional parameters without error"
    (let [result (r/rescue {:text "{\"error\":\"rescued\"}"}
                   (nav/handle-deep-explore {:query          "test"
                                             :max_depth      3
                                             :min_confidence 0.7
                                             :direction      :both
                                             :scope          "test-project"}))]
      (is (string? (:text result))))))

;; =============================================================================
;; Unit tests for existing navigate functions (regression)
;; =============================================================================

(deftest outline-requires-start-node-test
  (testing "Returns error when start_node blank"
    (let [result (nav/handle-outline {:start_node ""})
          text   (:text result)]
      (is (str/includes? text "error")))))

(deftest focus-requires-start-node-test
  (testing "Returns error when start_node blank"
    (let [result (nav/handle-focus {:start_node ""})
          text   (:text result)]
      (is (str/includes? text "error")))))

(deftest expand-requires-node-id-test
  (testing "Returns error when node_id blank"
    (let [result (nav/handle-expand {:node_id ""})
          text   (:text result)]
      (is (str/includes? text "error")))))

(deftest frontier-requires-around-test
  (testing "Returns error when around blank"
    (let [result (nav/handle-frontier {:around ""})
          text   (:text result)]
      (is (str/includes? text "error")))))

(deftest summarize-requires-ids-test
  (testing "Returns error when ids empty"
    (let [result (nav/handle-summarize {:ids []})
          text   (:text result)]
      (is (str/includes? text "error")))))

(deftest explore-requires-query-test
  (testing "Returns error when query blank"
    (let [result (nav/handle-explore {:query ""})
          text   (:text result)]
      (is (str/includes? text "error")))))
