;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.similarity-test
  "Tests for structural similarity functions.

   Tests use DataScript fixture for isolated KG state.
   Verifies: relation signatures, Jaccard metrics, batch operations,
   and structural role detection."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [hive-mcp.knowledge-graph.edges :as edges]
            [hive-knowledge.graph.similarity :as sim]
            [clojure.string]))

;; Use DataScript for fast in-memory tests
(use-fixtures :each fixtures/datascript-fixture)

;; =============================================================================
;; Helper: Seed test graph
;; =============================================================================

(defn- seed-graph!
  "Create a test graph with known structure:

   node-a --implements--> node-c
   node-a --depends-on--> node-d
   node-b --implements--> node-c
   node-b --depends-on--> node-d
   node-b --refines-----> node-e
   node-e --co-accessed-> node-f
   node-f --derives-from> node-c

   Nodes A and B have very similar signatures (both implement C, depend on D).
   Node B has an extra refines edge.
   Nodes E and F are disconnected from A/B's pattern."
  []
  (edges/add-edge! {:from "node-a" :to "node-c" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-a" :to "node-d" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "node-c" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "node-d" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "node-e" :relation :refines
                    :scope "test" :confidence 0.8})
  (edges/add-edge! {:from "node-e" :to "node-f" :relation :co-accessed
                    :scope "test" :confidence 0.5})
  (edges/add-edge! {:from "node-f" :to "node-c" :relation :derived-from
                    :scope "test" :confidence 0.9}))

;; =============================================================================
;; Relation Signature Tests
;; =============================================================================

(deftest test-relation-signature-empty
  (testing "Node with no edges returns empty signature"
    (let [sig (sim/relation-signature "nonexistent-node")]
      (is (= {} (:outgoing-types sig)))
      (is (= {} (:incoming-types sig)))
      (is (= #{} (:outgoing-neighbors sig)))
      (is (= #{} (:incoming-neighbors sig)))
      (is (= 0 (:degree sig))))))

(deftest test-relation-signature-outgoing-only
  (testing "Node with only outgoing edges"
    (seed-graph!)
    (let [sig (sim/relation-signature "node-a")]
      (is (= {:implements 1, :depends-on 1} (:outgoing-types sig)))
      (is (= {} (:incoming-types sig)))
      (is (= #{"node-c" "node-d"} (:outgoing-neighbors sig)))
      (is (= #{} (:incoming-neighbors sig)))
      (is (= 2 (:degree sig))))))

(deftest test-relation-signature-mixed
  (testing "Node with both incoming and outgoing edges"
    (seed-graph!)
    (let [sig (sim/relation-signature "node-c")]
      ;; node-c has: incoming implements from a,b and incoming derived-from from f
      ;; no outgoing edges
      (is (= {} (:outgoing-types sig)))
      (is (= {:implements 2, :derived-from 1} (:incoming-types sig)))
      (is (= #{} (:outgoing-neighbors sig)))
      (is (= #{"node-a" "node-b" "node-f"} (:incoming-neighbors sig)))
      (is (= 3 (:degree sig))))))

(deftest test-relation-signature-node-b
  (testing "Node B has extra refines edge compared to node A"
    (seed-graph!)
    (let [sig (sim/relation-signature "node-b")]
      (is (= {:implements 1, :depends-on 1, :refines 1} (:outgoing-types sig)))
      (is (= {} (:incoming-types sig)))
      (is (= #{"node-c" "node-d" "node-e"} (:outgoing-neighbors sig)))
      (is (= 3 (:degree sig))))))

;; =============================================================================
;; Jaccard / Similarity Metric Tests
;; =============================================================================

(deftest test-neighbor-overlap-identical
  (testing "Identical signatures have perfect neighbor overlap"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          result (sim/neighbor-overlap sig-a sig-a)]
      (is (= 1.0 (:outgoing result)))
      (is (= 1.0 (:incoming result)))
      (is (= 1.0 (:combined result))))))

(deftest test-neighbor-overlap-partial
  (testing "Partially overlapping neighbors produce partial Jaccard"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-b (sim/relation-signature "node-b")
          result (sim/neighbor-overlap sig-a sig-b)]
      ;; A outgoing: #{c, d}, B outgoing: #{c, d, e}
      ;; Jaccard = |{c,d}| / |{c,d,e}| = 2/3
      (is (> (:outgoing result) 0.6))
      (is (< (:outgoing result) 0.7))
      ;; Both have empty incoming, so Jaccard = 1.0 (vacuous truth)
      (is (= 1.0 (:incoming result))))))

(deftest test-neighbor-overlap-disjoint
  (testing "Completely disjoint neighbors produce 0"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          ;; e has outgoing to f only, a has outgoing to c,d - disjoint
          sig-e (sim/relation-signature "node-e")
          result (sim/neighbor-overlap sig-a sig-e)]
      (is (= 0.0 (:outgoing result))))))

(deftest test-edge-type-similarity-identical
  (testing "Identical edge-type distributions score 1.0"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          result (sim/edge-type-similarity sig-a sig-a)]
      (is (= 1.0 (:outgoing result)))
      (is (= 1.0 (:incoming result)))
      (is (= 1.0 (:combined result))))))

(deftest test-edge-type-similarity-partial
  (testing "A and B have overlapping but not identical edge types"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-b (sim/relation-signature "node-b")
          result (sim/edge-type-similarity sig-a sig-b)]
      ;; A outgoing: {:implements 1, :depends-on 1}
      ;; B outgoing: {:implements 1, :depends-on 1, :refines 1}
      ;; multiset-Jaccard = (1+1+0)/(1+1+1) = 2/3
      (is (> (:outgoing result) 0.6))
      (is (< (:outgoing result) 0.7))
      ;; Both have empty incoming types -> 1.0
      (is (= 1.0 (:incoming result))))))

;; =============================================================================
;; Combined Structural Similarity Tests
;; =============================================================================

(deftest test-structural-similarity-self
  (testing "Self-similarity is 1.0"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          result (sim/structural-similarity sig-a sig-a)]
      (is (= 1.0 (:score result)))
      (is (= 1.0 (get-in result [:details :edge-type])))
      (is (= 1.0 (get-in result [:details :neighbor])))
      (is (= 1.0 (get-in result [:details :degree]))))))

(deftest test-structural-similarity-a-vs-b
  (testing "A and B are highly similar (shared implements + depends-on)"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-b (sim/relation-signature "node-b")
          result (sim/structural-similarity sig-a sig-b)]
      ;; Should be high but not perfect (B has extra refines edge)
      (is (> (:score result) 0.6)
          "A and B should be significantly similar")
      (is (< (:score result) 1.0)
          "A and B should not be perfectly similar (B has extra edge)"))))

(deftest test-structural-similarity-a-vs-e
  (testing "A and E are structurally dissimilar"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-e (sim/relation-signature "node-e")
          result (sim/structural-similarity sig-a sig-e)]
      ;; A: outgoing {implements, depends-on} -> {c, d}
      ;; E: outgoing {co-accessed} -> {f}, incoming {refines} from {b}
      ;; Very different structures
      (is (< (:score result) 0.5)
          "A and E should have low structural similarity"))))

(deftest test-structural-similarity-custom-weights
  (testing "Custom weights change the score"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-b (sim/relation-signature "node-b")
          default-result (sim/structural-similarity sig-a sig-b)
          ;; Weight neighbor overlap heavily
          neighbor-weighted (sim/structural-similarity sig-a sig-b
                                                       {:weights {:edge-type 0.1
                                                                  :neighbor  0.8
                                                                  :degree    0.1}})]
      ;; Scores should differ with different weights
      (is (not= (:score default-result) (:score neighbor-weighted))
          "Different weights should produce different scores"))))

;; =============================================================================
;; Batch Operations Tests
;; =============================================================================

(deftest test-build-signature-index
  (testing "Signature index covers all nodes in edges"
    (seed-graph!)
    (let [index (sim/build-signature-index)]
      ;; Should include all nodes that appear in edges
      (is (contains? index "node-a"))
      (is (contains? index "node-b"))
      (is (contains? index "node-c"))
      (is (contains? index "node-d"))
      (is (contains? index "node-e"))
      (is (contains? index "node-f"))
      ;; Each entry should be a valid signature
      (is (map? (:outgoing-types (get index "node-a"))))
      (is (set? (:outgoing-neighbors (get index "node-a")))))))

(deftest test-build-signature-index-scoped
  (testing "Scoped index only includes nodes from that scope"
    (seed-graph!)
    ;; Add an edge in different scope
    (edges/add-edge! {:from "other-x" :to "other-y" :relation :implements
                      :scope "other-project" :confidence 1.0})
    (let [test-index (sim/build-signature-index {:scope "test"})
          other-index (sim/build-signature-index {:scope "other-project"})]
      (is (contains? test-index "node-a"))
      (is (not (contains? test-index "other-x")))
      (is (contains? other-index "other-x"))
      (is (not (contains? other-index "node-a"))))))

(deftest test-find-structurally-similar
  (testing "Find entries similar to node-a"
    (seed-graph!)
    (let [results (sim/find-structurally-similar "node-a" {:threshold 0.3})]
      ;; node-b should be the most similar to node-a
      (is (seq results) "Should find at least one similar entry")
      (is (= "node-b" (:node-id (first results)))
          "node-b should be most similar to node-a")
      (is (> (:score (first results)) 0.5)
          "node-b should have a decent similarity score"))))

(deftest test-find-structurally-similar-limit
  (testing "Limit parameter caps results"
    (seed-graph!)
    (let [results (sim/find-structurally-similar "node-a" {:threshold 0.0
                                                           :limit 2})]
      (is (<= (count results) 2)))))

(deftest test-find-structurally-similar-threshold
  (testing "High threshold filters out weak matches"
    (seed-graph!)
    (let [results (sim/find-structurally-similar "node-a" {:threshold 0.99})]
      ;; Only self would score 0.99+ but self is excluded
      (is (empty? results)
          "Very high threshold should return no results"))))

(deftest test-pairwise-similarity
  (testing "Convenience function matches full pipeline"
    (seed-graph!)
    (let [sig-a (sim/relation-signature "node-a")
          sig-b (sim/relation-signature "node-b")
          manual (sim/structural-similarity sig-a sig-b)
          convenience (sim/pairwise-similarity "node-a" "node-b")]
      (is (= (:score manual) (:score convenience))
          "Pairwise should match manual signature computation"))))

;; =============================================================================
;; Structural Role Detection Tests
;; =============================================================================

(deftest test-find-structural-roles-empty
  (testing "Empty graph has no roles"
    (let [roles (sim/find-structural-roles)]
      (is (empty? roles)))))

(deftest test-find-structural-roles-ignore-counts
  (testing "Ignoring counts groups by relation type presence"
    (seed-graph!)
    ;; Add another node with same relation types as node-a but different counts
    (edges/add-edge! {:from "node-g" :to "node-c" :relation :implements
                      :scope "test" :confidence 1.0})
    (edges/add-edge! {:from "node-g" :to "node-d" :relation :depends-on
                      :scope "test" :confidence 1.0})
    (let [roles (sim/find-structural-roles {:ignore-counts true})
          matching-role (first (filter #(some #{"node-a"} (:members %)) roles))]
      ;; node-a and node-g should be in the same role
      ;; (both have outgoing #{:implements :depends-on}, no incoming)
      (is (some? matching-role)
          "Should find a role containing node-a")
      (is (some #{"node-g"} (:members matching-role))
          "node-g should be in the same role as node-a"))))

(deftest test-find-structural-roles-exact
  (testing "Exact match groups only identical signatures"
    (seed-graph!)
    ;; node-a has exactly {:implements 1 :depends-on 1}
    ;; node-b has {:implements 1 :depends-on 1 :refines 1} -- different!
    ;; Add node-g identical to node-a
    (edges/add-edge! {:from "node-g" :to "node-c" :relation :implements
                      :scope "test" :confidence 1.0})
    (edges/add-edge! {:from "node-g" :to "node-d" :relation :depends-on
                      :scope "test" :confidence 1.0})
    (let [roles (sim/find-structural-roles {:ignore-counts false})
          a-role (first (filter #(some #{"node-a"} (:members %)) roles))]
      (is (some? a-role))
      ;; node-g should be in same role
      (is (some #{"node-g"} (:members a-role)))
      ;; node-b should NOT be in same role (has extra :refines)
      (is (not (some #{"node-b"} (:members a-role)))))))

(deftest test-find-structural-roles-min-group-size
  (testing "min-group-size filters out singletons"
    (seed-graph!)
    (let [roles-2 (sim/find-structural-roles {:min-group-size 2})
          roles-1 (sim/find-structural-roles {:min-group-size 1})]
      ;; With min-group-size 1, more roles should be visible
      (is (>= (count roles-1) (count roles-2))))))

;; =============================================================================
;; Similarity Report Tests
;; =============================================================================

(deftest test-similarity-report
  (testing "Report includes all components"
    (seed-graph!)
    (let [report (sim/similarity-report "node-a" {:threshold 0.3})]
      (is (= "node-a" (:node-id report)))
      (is (map? (:signature report)))
      (is (contains? (:signature report) :outgoing-types))
      (is (contains? (:signature report) :incoming-types))
      (is (contains? (:signature report) :degree))
      (is (vector? (:similar report)))
      (is (vector? (:roles report))))))

;; =============================================================================
;; Classify Abstraction Level Tests (L3+ Algorithm)
;; =============================================================================

(deftest test-classify-returns-nil-for-no-signal
  (testing "classify returns nil when no keyword signal found (fall back to caller)"
    (is (nil? (sim/classify-abstraction-level "note" "some ordinary content" [] 2)))))

(deftest test-classify-content-keyword-l4
  (testing "Content with L4 keywords bumps up"
    (is (= 4 (sim/classify-abstraction-level "note" "axiom: must always test" [] 2)))
    (is (= 4 (sim/classify-abstraction-level "note" "decision: use Clojure" [] 2)))
    (is (= 4 (sim/classify-abstraction-level "note" "This is inviolable" [] 2)))))

(deftest test-classify-content-keyword-l3
  (testing "Content with L3 keywords bumps up"
    (is (= 3 (sim/classify-abstraction-level "note" "convention: use kebab-case" [] 2)))
    (is (= 3 (sim/classify-abstraction-level "note" "pattern: repository per module" [] 2)))))

(deftest test-classify-content-keyword-l1
  (testing "Content with L1 keywords bumps down"
    (is (= 1 (sim/classify-abstraction-level "convention" "file: src/foo.clj broken" [] 3)))
    (is (= 1 (sim/classify-abstraction-level "note" "git commit abc123" [] 2)))
    (is (= 1 (sim/classify-abstraction-level "note" "at line 42" [] 2)))))

(deftest test-classify-does-not-override-equal-level
  (testing "Returns nil when keyword level matches heuristic (no override needed)"
    ;; L4 content with L4 heuristic — no need to override
    (is (nil? (sim/classify-abstraction-level "decision" "axiom: always validate" [] 4)))))

(deftest test-classify-with-graph-position-isolated-node
  (testing "Graph position: isolated node (no edges) returns L1"
    ;; No seeded graph, so node has zero edges
    (is (= 1 (sim/classify-with-graph-position "orphan-node" "note" "some text" 2)))))

(deftest test-classify-with-graph-position-l4-intent
  (testing "Graph position: node with many incoming :implements is L4"
    (seed-graph!)
    ;; node-c has incoming :implements from node-a and node-b, plus :derived-from from node-f
    ;; implements-in=2 → should classify as L4
    (is (= 4 (sim/classify-with-graph-position "node-c" "note" "some content" 2)))))

(deftest test-classify-with-graph-position-no-override
  (testing "Graph position: node with mixed edges returns nil (no override)"
    (seed-graph!)
    ;; node-a has 2 outgoing edges (implements, depends-on), no incoming
    ;; graph-position-level returns nil for outgoing-only nodes
    (let [result (sim/classify-with-graph-position "node-a" "note" "ordinary content" 2)]
      ;; Should fall through to heuristic level = 2
      (is (= 2 result)))))

;; =============================================================================
;; Knowledge Gap Detection Tests (L3+ Algorithm)
;; =============================================================================

(deftest test-extract-knowledge-gaps-no-refs
  (testing "Content with no memory IDs returns nil (fall back to caller)"
    (is (nil? (sim/extract-knowledge-gaps "some ordinary content" ["existing-gap"])))))

(deftest test-extract-knowledge-gaps-dangling-refs
  (testing "Content referencing non-existent IDs detects dangling references"
    (let [result (sim/extract-knowledge-gaps
                  "See entry 20260101120000-abcd1234 for details"
                  ["existing-gap"])]
      (is (vector? result))
      (is (> (count result) 1))
      (is (some #(clojure.string/includes? % "dangling-reference") result)))))

(deftest test-detect-missing-reverse-edges
  (testing "Missing :depends-on reverse for :implements edges"
    (seed-graph!)
    ;; node-a :implements node-c, but node-c has no :depends-on node-a
    (let [gaps (sim/detect-all-knowledge-gaps)]
      (is (vector? gaps))
      ;; Should find missing reverse edges for implements edges
      (is (some #(= :missing-reverse-edge (:gap-type %)) gaps)))))

(deftest test-detect-stale-chains
  (testing "Stale chain detection finds dead dependency targets"
    (seed-graph!)
    ;; Add a depends-on edge to a dead node
    (edges/add-edge! {:from "node-a" :to "dead-node-xyz"
                      :relation :depends-on
                      :scope "test" :confidence 1.0})
    (let [gaps (sim/detect-all-knowledge-gaps)]
      (is (some #(and (= :stale-chain (:gap-type %))
                      (= "node-a" (:node-id %)))
                gaps)))))

(deftest test-detect-all-gaps-respects-scope
  (testing "Scope filter limits gap detection"
    (seed-graph!)
    (edges/add-edge! {:from "other-a" :to "other-b" :relation :implements
                      :scope "other-project" :confidence 1.0})
    (let [test-gaps (sim/detect-all-knowledge-gaps {:scope "test"})
          _other-gaps (sim/detect-all-knowledge-gaps {:scope "other-project"})]
      ;; Gaps from different scopes should not mix
      (is (not-any? #(clojure.string/includes? (str (:node-id %)) "other-")
                    test-gaps)))))
