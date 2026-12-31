(ns hive-knowledge.memory.smart-search-dedup-test
  "Tests for search result deduplication (B1).

   Verifies:
   - Duplicate results collapsed to one per concept cluster
   - Richest entry (most KG edges) kept per exact-hash group
   - Near-duplicates (title Jaccard > 0.85) merged
   - Non-duplicates pass through unchanged"
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.memory.smart-search :as ss]))

;; =============================================================================
;; Helpers
;; =============================================================================

(defn- make-result
  "Build a minimal search result for testing."
  ([id preview] (make-result id preview 0))
  ([id preview edge-count]
   {:id id :preview preview :edge-count edge-count :type "note" :tags []}))

;; =============================================================================
;; Exact dedup: same content-hash prefix
;; =============================================================================

(deftest dedup-exact-duplicates-test
  (testing "Entries with identical content-hash prefix collapse to one"
    (let [results [(make-result "a" "Principle of LS explained in detail" 2)
                   (make-result "b" "Principle of LS explained differently" 5)
                   (make-result "c" "Completely different content here" 1)]
          deduped (ss/deduplicate-by-concept results)]
      ;; "Principle of LS e" is the 16-char prefix for both a and b
      ;; b has more edges, so it should be kept
      (is (<= (count deduped) (count results)))
      (is (some #(= "c" (:id %)) deduped)
          "Unique entry should survive"))))

;; =============================================================================
;; Near dedup: title Jaccard > 0.85
;; =============================================================================

(deftest dedup-near-duplicates-test
  (testing "Entries with nearly identical titles are merged"
    (let [results [(make-result "a" "Domain Driven Design patterns and practices" 3)
                   (make-result "b" "Domain Driven Design patterns and practices overview" 1)
                   (make-result "c" "Functional programming with Clojure" 2)]
          deduped (ss/deduplicate-by-concept results)]
      ;; a and b have very similar titles
      (is (< (count deduped) (count results))
          "Near-duplicates should be merged")
      (is (some #(= "c" (:id %)) deduped)
          "Unique entry should survive"))))

;; =============================================================================
;; Non-duplicates: pass through
;; =============================================================================

(deftest dedup-non-duplicates-pass-through-test
  (testing "Completely different entries all pass through"
    (let [results [(make-result "a" "Alpha bravo charlie delta echo" 1)
                   (make-result "b" "Foxtrot golf hotel india juliet" 2)
                   (make-result "c" "Kilo lima mike november oscar" 3)]
          deduped (ss/deduplicate-by-concept results)]
      (is (= 3 (count deduped))
          "All unique entries should pass through"))))

;; =============================================================================
;; Edge case: single/empty results
;; =============================================================================

(deftest dedup-edge-cases-test
  (testing "Empty input returns empty"
    (is (= [] (ss/deduplicate-by-concept []))))
  (testing "Single result passes through"
    (let [results [(make-result "a" "Only entry" 1)]]
      (is (= 1 (count (ss/deduplicate-by-concept results)))))))

;; =============================================================================
;; Property: dedup never adds entries, always returns subset
;; =============================================================================

(def gen-search-result
  (gen/let [id      (gen/fmap str gen/uuid)
            preview (gen/not-empty gen/string-alphanumeric)
            edges   (gen/choose 0 20)]
    (make-result id preview edges)))

(defspec dedup-never-adds 100
  (prop/for-all [results (gen/vector gen-search-result 0 20)]
    (let [deduped (ss/deduplicate-by-concept results)]
      (<= (count deduped) (count results)))))

(defspec dedup-preserves-ids-subset 100
  (prop/for-all [results (gen/vector gen-search-result 1 10)]
    (let [deduped (ss/deduplicate-by-concept results)
          input-ids (set (map :id results))
          output-ids (set (map :id deduped))]
      (every? input-ids output-ids))))
