;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.cross-pollination-test
  "Tests for cross-pollination scoring, candidacy, and promotion tiers.

   All functions under test are pure (tag-based, no DB access).
   No fixtures needed — entries are constructed inline."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph.cross-pollination :as xpoll]))

;; =============================================================================
;; Helper
;; =============================================================================

(defn- entry-with-projects
  "Build a minimal entry with xpoll:project: tags for the given project IDs."
  [project-ids & {:keys [duration type extra-tags]
                  :or   {extra-tags []}}]
  (cond-> {:tags (into (mapv #(str "xpoll:project:" %) project-ids)
                       extra-tags)}
    duration (assoc :duration duration)
    type     (assoc :type type)))

;; =============================================================================
;; cross-pollination-score Tests
;; =============================================================================

(deftest score-zero-projects-test
  (testing "Entry with no xpoll tags scores 0.0"
    (is (= 0.0 (xpoll/cross-pollination-score {:tags []})))))

(deftest score-nil-tags-test
  (testing "Entry with no :tags key scores 0.0"
    (is (= 0.0 (xpoll/cross-pollination-score {})))))

(deftest score-one-project-test
  (testing "1 project scores 1 * :cross-project weight (3.0)"
    (is (= 3.0 (xpoll/cross-pollination-score
                (entry-with-projects ["proj-a"]))))))

(deftest score-two-projects-test
  (testing "2 projects scores 2 * 3.0 = 6.0"
    (is (= 6.0 (xpoll/cross-pollination-score
                (entry-with-projects ["proj-a" "proj-b"]))))))

(deftest score-four-projects-test
  (testing "4 projects scores 4 * 3.0 = 12.0"
    (is (= 12.0 (xpoll/cross-pollination-score
                 (entry-with-projects ["a" "b" "c" "d"]))))))

(deftest score-ignores-non-xpoll-tags-test
  (testing "Non-xpoll tags do not contribute to score"
    (let [entry {:tags ["scope:project:foo"
                        "session:2026-01-01"
                        "xpoll:project:proj-a"]}]
      (is (= 3.0 (xpoll/cross-pollination-score entry))))))

(deftest score-deduplicates-projects-test
  (testing "Duplicate xpoll project tags count as one project"
    (let [entry {:tags ["xpoll:project:proj-a" "xpoll:project:proj-a"]}]
      (is (= 3.0 (xpoll/cross-pollination-score entry))))))

(deftest score-mixed-tags-test
  (testing "Score correct when entry has mixed xpoll and non-xpoll tags"
    (let [entry (entry-with-projects ["x" "y"]
                                     :extra-tags ["catchup-priority" "scope:project:z"])]
      (is (= 6.0 (xpoll/cross-pollination-score entry))))))

;; =============================================================================
;; cross-pollination-candidate? Tests
;; =============================================================================

(deftest candidate-basic-eligible-test
  (testing "Entry with 2+ projects, non-permanent, non-axiom is a candidate"
    (let [entry (entry-with-projects ["a" "b"] :duration "medium" :type "note")]
      (is (true? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-one-project-ineligible-test
  (testing "Entry with only 1 project is NOT a candidate"
    (let [entry (entry-with-projects ["a"] :duration "short" :type "note")]
      (is (false? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-zero-projects-ineligible-test
  (testing "Entry with 0 xpoll tags is NOT a candidate"
    (is (false? (xpoll/cross-pollination-candidate?
                 {:tags [] :duration "short" :type "note"})))))

(deftest candidate-nil-tags-ineligible-test
  (testing "Entry with no :tags key is NOT a candidate"
    (is (false? (xpoll/cross-pollination-candidate?
                 {:duration "short" :type "note"})))))

(deftest candidate-permanent-excluded-test
  (testing "Permanent entries are NOT candidates even with 2+ projects"
    (let [entry (entry-with-projects ["a" "b"] :duration "permanent" :type "note")]
      (is (false? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-axiom-excluded-test
  (testing "Axiom entries are NOT candidates even with 2+ projects"
    (let [entry (entry-with-projects ["a" "b"] :duration "medium" :type "axiom")]
      (is (false? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-permanent-axiom-excluded-test
  (testing "Entry that is both permanent AND axiom is excluded"
    (let [entry (entry-with-projects ["a" "b" "c"] :duration "permanent" :type "axiom")]
      (is (false? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-custom-min-projects-test
  (testing "Custom min-projects threshold changes eligibility"
    (let [entry (entry-with-projects ["a" "b"] :duration "short" :type "note")]
      (is (true? (xpoll/cross-pollination-candidate? entry {:min-projects 2})))
      (is (false? (xpoll/cross-pollination-candidate? entry {:min-projects 3}))))))

(deftest candidate-three-projects-min-3-test
  (testing "3 projects passes min-projects 3"
    (let [entry (entry-with-projects ["a" "b" "c"] :duration "short" :type "note")]
      (is (true? (xpoll/cross-pollination-candidate? entry {:min-projects 3}))))))

(deftest candidate-default-opts-arity-test
  (testing "Single-arity call uses default opts (min-projects 2)"
    (let [entry (entry-with-projects ["a" "b"] :duration "short" :type "note")]
      (is (= (xpoll/cross-pollination-candidate? entry)
             (xpoll/cross-pollination-candidate? entry {}))))))

(deftest candidate-short-duration-eligible-test
  (testing "Short-duration entries are eligible"
    (let [entry (entry-with-projects ["a" "b"] :duration "short" :type "convention")]
      (is (true? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-long-duration-eligible-test
  (testing "Long-duration entries are eligible (not permanent)"
    (let [entry (entry-with-projects ["a" "b"] :duration "long" :type "decision")]
      (is (true? (xpoll/cross-pollination-candidate? entry))))))

(deftest candidate-ephemeral-duration-eligible-test
  (testing "Ephemeral-duration entries are eligible"
    (let [entry (entry-with-projects ["a" "b"] :duration "ephemeral" :type "note")]
      (is (true? (xpoll/cross-pollination-candidate? entry))))))

;; =============================================================================
;; cross-pollination-promotion-tiers Tests
;; =============================================================================

(deftest tiers-zero-projects-test
  (testing "0 projects = 0 tiers"
    (is (= 0 (xpoll/cross-pollination-promotion-tiers {:tags []})))))

(deftest tiers-nil-tags-test
  (testing "No :tags key = 0 tiers"
    (is (= 0 (xpoll/cross-pollination-promotion-tiers {})))))

(deftest tiers-one-project-test
  (testing "1 project = 0 tiers (insufficient cross-pollination)"
    (is (= 0 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects ["a"]))))))

(deftest tiers-two-projects-test
  (testing "2 projects = +1 tier (e.g., short -> medium)"
    (is (= 1 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects ["a" "b"]))))))

(deftest tiers-three-projects-test
  (testing "3 projects = +2 tiers (e.g., short -> long)"
    (is (= 2 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects ["a" "b" "c"]))))))

(deftest tiers-four-projects-test
  (testing "4 projects = 4 tiers (promote to permanent)"
    (is (= 4 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects ["a" "b" "c" "d"]))))))

(deftest tiers-five-projects-test
  (testing "5+ projects still = 4 tiers (capped at permanent)"
    (is (= 4 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects ["a" "b" "c" "d" "e"]))))))

(deftest tiers-ten-projects-test
  (testing "Many projects still = 4 tiers (capped)"
    (is (= 4 (xpoll/cross-pollination-promotion-tiers
              (entry-with-projects (map str (range 10))))))))

(deftest tiers-duplicates-not-counted-test
  (testing "Duplicate project tags don't inflate tier count"
    ;; 2 unique projects with duplicates = 1 tier, not more
    (let [entry {:tags ["xpoll:project:a" "xpoll:project:a"
                        "xpoll:project:b" "xpoll:project:b"]}]
      (is (= 1 (xpoll/cross-pollination-promotion-tiers entry))))))
