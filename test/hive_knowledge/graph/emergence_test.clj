;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.emergence-test
  "Tests for L3 emergence detection and synthetic node creation.

   Tests cover:
   - Cluster detection from structural roles
   - Fuzzy expansion of role groups
   - Cluster scoring (cohesion, confidence)
   - Synthetic node creation with projection edges
   - Deduplication against existing synthetics
   - Dry-run mode
   - Edge cases (empty graph, single node, no clusters)

   Each test uses a fresh DataScript connection via fixture."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-knowledge.graph.emergence :as emergence]
            [hive-knowledge.graph.similarity :as sim]
            [hive-knowledge.graph.synthetic :as synth]
            [hive-mcp.knowledge-graph.edges :as edges]
            [hive-mcp.knowledge-graph.store.fixtures :as fixtures]
            [clojure.string]
            [hive-spi.memory.ports :as mem-ports]
            [hive-spi.memory.registry :as mem-registry]
            [hive-cache.mem-guard :as memg]))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

;; Registered below the stub memory-store helpers it composes with.

;; =============================================================================
;; Helper Functions
;; =============================================================================

(use-fixtures :once (fn [f] (synth/register-schema!) (f)))

(defn- seed-clustered-graph!
  "Create a test graph with two clear structural clusters:

   Cluster 1 (implements + depends-on pattern):
     node-a --implements--> target-1
     node-a --depends-on--> target-2
     node-b --implements--> target-1
     node-b --depends-on--> target-2
     node-c --implements--> target-1
     node-c --depends-on--> target-2

   Cluster 2 (refines + co-accessed pattern):
     node-x --refines------> target-3
     node-x --co-accessed--> target-4
     node-y --refines------> target-3
     node-y --co-accessed--> target-4

   Outlier (unique pattern):
     node-z --derives-from-> target-5"
  []
  ;; Cluster 1: a, b, c all have identical outgoing signatures
  (edges/add-edge! {:from "node-a" :to "target-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-a" :to "target-2" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "target-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "target-2" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-c" :to "target-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-c" :to "target-2" :relation :depends-on
                    :scope "test" :confidence 1.0})

  ;; Cluster 2: x, y have identical outgoing signatures
  (edges/add-edge! {:from "node-x" :to "target-3" :relation :refines
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-x" :to "target-4" :relation :co-accessed
                    :scope "test" :confidence 0.8})
  (edges/add-edge! {:from "node-y" :to "target-3" :relation :refines
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-y" :to "target-4" :relation :co-accessed
                    :scope "test" :confidence 0.8})

  ;; Outlier: unique signature, should not cluster
  (edges/add-edge! {:from "node-z" :to "target-5" :relation :derived-from
                    :scope "test" :confidence 1.0}))

(defn- seed-fuzzy-graph!
  "Create a graph where some nodes are close-but-not-identical:

   node-a: implements + depends-on
   node-b: implements + depends-on + refines  (fuzzy match to a)
   node-c: implements + depends-on             (exact match to a)"
  []
  (edges/add-edge! {:from "node-a" :to "t-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-a" :to "t-2" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "t-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "t-2" :relation :depends-on
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-b" :to "t-3" :relation :refines
                    :scope "test" :confidence 0.8})
  (edges/add-edge! {:from "node-c" :to "t-1" :relation :implements
                    :scope "test" :confidence 1.0})
  (edges/add-edge! {:from "node-c" :to "t-2" :relation :depends-on
                    :scope "test" :confidence 1.0}))

(defn- seed-fuzzy-context-graph!
  "`seed-fuzzy-graph!` plus a fourth exact match (node-d: implements +
   depends-on) and an unrelated refines + co-accessed pair (x y) beside an
   outlier (z). Community detection then yields two cores of different
   confidence: the exact a-c-d core, and the looser x-y community that only
   a lowered cohesion gate keeps. The near-match node-b joins neither."
  []
  (seed-fuzzy-graph!)
  (doseq [[f t r c] [["node-d" "t-1" :implements 1.0] ["node-d" "t-2" :depends-on 1.0]
                     ["node-x" "t-4" :refines 1.0] ["node-x" "t-5" :co-accessed 0.8]
                     ["node-y" "t-4" :refines 1.0] ["node-y" "t-5" :co-accessed 0.8]
                     ["node-z" "t-6" :derived-from 1.0]]]
    (edges/add-edge! {:from f :to t :relation r :scope "test" :confidence c})))

(defn- resolving-memory-store
  "Stub IMemoryStore whose get-entry resolves every id to a live entry in
   project \"test\". create-synthetic-node! gates on emergence-guard, which
   resolves each member through the registered memory stores; without a store
   every member is dangling and creation is refused."
  []
  (reify mem-ports/IMemoryStore
    (get-entry [_ id] {:id id :project-id "test" :type "note" :content id})))

(defn- with-resolving-memory-store
  "Fixture: register the stub store on the memory-store registry port for one
   test and unregister it afterwards."
  [f]
  (mem-registry/register-store! ::stub (resolving-memory-store))
  (try (f) (finally (mem-registry/unregister-store! ::stub))))


;; =============================================================================
;; detect-emergent-clusters Tests
;; =============================================================================

(defn- with-heap-ok
  "Fixture: pin the heap gate open. detect-and-create! aborts wholesale when
   hive-cache.mem-guard reports pressure, and inside a 2g full-suite JVM the
   heap routinely sits above the soft line, so the end-to-end tests below
   would assert on an abort they did not ask for. The abort path itself is
   covered by detect-and-create-aborts-under-heap-pressure-test."
  [f]
  (with-redefs [memg/check (fn [& _] {:level :ok :heap-pct 10})]
    (f)))

(use-fixtures :each fixtures/datascript-fixture with-resolving-memory-store with-heap-ok)

(deftest detect-empty-graph-test
  (testing "Empty graph produces no clusters"
    (let [clusters (emergence/detect-emergent-clusters {:scope "test"})]
      (is (vector? clusters))
      (is (empty? clusters)))))

(deftest detect-single-node-test
  (testing "Single node with one edge produces no clusters"
    (edges/add-edge! {:from "lonely" :to "target" :relation :implements
                      :scope "test" :confidence 1.0})
    (let [clusters (emergence/detect-emergent-clusters {:scope "test"})]
      (is (empty? clusters)))))

(deftest detect-finds-cluster-test
  (testing "Detects cluster of structurally identical nodes"
    (seed-clustered-graph!)
    (let [clusters (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3})]
      (is (seq clusters) "Should detect at least one cluster")
      ;; The 3-member cluster (a, b, c) should be detected
      (let [big-cluster (first (filter #(>= (:member-count %) 3) clusters))]
        (is (some? big-cluster) "Should find the 3-member cluster")
        (when big-cluster
          (is (contains? (:members big-cluster) "node-a"))
          (is (contains? (:members big-cluster) "node-b"))
          (is (contains? (:members big-cluster) "node-c")))))))

(deftest detect-finds-multiple-clusters-test
  (testing "Detects multiple distinct clusters"
    (seed-clustered-graph!)
    ;; Community-seeded detection keeps only cores of >= 3 cohesive members
    ;; (the attractor floor), so the x-y group gets a third member here.
    (edges/add-edge! {:from "node-w" :to "target-3" :relation :refines
                      :scope "test" :confidence 1.0})
    (edges/add-edge! {:from "node-w" :to "target-4" :relation :co-accessed
                      :scope "test" :confidence 0.8})
    (let [clusters (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3 :include-existing true})]
      ;; Should find at least 2 clusters (the a-b-c group and the w-x-y group)
      (is (>= (count clusters) 2)
          "Should detect at least 2 clusters"))))

(deftest detect-outlier-excluded-test
  (testing "Outlier node does not form a cluster"
    (seed-clustered-graph!)
    (let [clusters (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3})
          all-members (into #{} (mapcat :members clusters))]
      (is (not (contains? all-members "node-z"))
          "Outlier node-z should not be in any cluster"))))

(deftest detect-respects-confidence-threshold-test
  (testing "Higher confidence threshold filters out weak clusters"
    (seed-clustered-graph!)
    (let [low-threshold (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.1})
          high-threshold (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.9})]
      (is (>= (count low-threshold) (count high-threshold))
          "Higher threshold should return fewer or equal clusters"))))

(deftest detect-respects-min-cluster-size-test
  (testing "min-cluster-size filters small clusters"
    (seed-clustered-graph!)
    (let [min2 (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3 :min-cluster-size 2})
          min3 (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3 :min-cluster-size 3})]
      (is (>= (count min2) (count min3))
          "Larger min-cluster-size should return fewer clusters"))))

(deftest detect-respects-max-clusters-test
  (testing "max-clusters limits output"
    (seed-clustered-graph!)
    (let [clusters (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.1 :max-clusters 1})]
      (is (<= (count clusters) 1)))))

(deftest detect-scoped-test
  (testing "Scope limits detection to scoped edges"
    (seed-clustered-graph!)
    ;; Add a cluster in a different scope
    (edges/add-edge! {:from "other-1" :to "other-t" :relation :implements
                      :scope "other-project" :confidence 1.0})
    (edges/add-edge! {:from "other-2" :to "other-t" :relation :implements
                      :scope "other-project" :confidence 1.0})
    (let [test-clusters (emergence/detect-emergent-clusters
                         {:scope "test" :confidence-threshold 0.3})
          _other-clusters (emergence/detect-emergent-clusters
                          {:scope "other-project" :confidence-threshold 0.3})
          test-members (into #{} (mapcat :members test-clusters))]
      ;; test scope should not contain other-project nodes
      (is (not (contains? test-members "other-1")))
      (is (not (contains? test-members "other-2"))))))

(deftest detect-cluster-has-required-keys-test
  (testing "Each cluster has required keys"
    (seed-clustered-graph!)
    (let [clusters (emergence/detect-emergent-clusters {:scope "test" :confidence-threshold 0.3})]
      (doseq [cluster clusters]
        (is (set? (:members cluster)) "members should be a set")
        (is (pos? (:member-count cluster)) "member-count should be positive")
        (is (number? (:cohesion cluster)) "cohesion should be a number")
        (is (number? (:confidence cluster)) "confidence should be a number")
        (is (<= 0.0 (:cohesion cluster) 1.0) "cohesion in [0,1]")
        (is (<= 0.0 (:confidence cluster) 1.0) "confidence in [0,1]")))))

(deftest detect-sorted-by-confidence-test
  (testing "Clusters are sorted by confidence descending"
    (seed-fuzzy-context-graph!)
    (let [clusters (emergence/detect-emergent-clusters
                    {:scope "test" :confidence-threshold 0.1 :threshold 0.3})
          confs    (map :confidence clusters)]
      (is (>= (count clusters) 2) "the fixture yields at least two clusters to order")
      (is (< 1 (count (distinct confs))) "their confidences differ, so the order is not vacuous")
      (is (apply >= confs) "Clusters should be sorted by confidence descending")
      (is (= #{"node-a" "node-c" "node-d"} (:members (first clusters)))
          "the exact-signature core ranks first"))))

;; =============================================================================
;; Fuzzy Expansion Tests
;; =============================================================================

(deftest detect-fuzzy-expansion-test
  (testing "A near-match does not join an exact-signature core"
    ;; Detection is community-seeded (Louvain, cores of >= 3 cohesive members),
    ;; not role-group fuzzy expansion: node-b's extra :refines edge keeps it
    ;; out of the a-c-d core even at a low similarity threshold.
    (seed-fuzzy-context-graph!)
    (let [clusters (emergence/detect-emergent-clusters
                    {:scope "test" :similarity-threshold 0.3 :confidence-threshold 0.1})
          all-members (into #{} (mapcat :members clusters))]
      (is (some #{#{"node-a" "node-c" "node-d"}} (map :members clusters))
          "the three exact-signature nodes form a cluster")
      (is (not (contains? all-members "node-b")) "the near-match is not pulled in")))
  (testing "with only two exact matches and one near-match there is no core"
    (fixtures/datascript-fixture
     (fn []
       (seed-fuzzy-graph!)
       (is (empty? (emergence/detect-emergent-clusters
                    {:scope "test" :similarity-threshold 0.3 :confidence-threshold 0.1})))))))

;; =============================================================================
;; create-synthetic-node! Tests
;; =============================================================================

(deftest create-synthetic-basic-test
  (testing "Creates a synthetic node from a cluster"
    (seed-clustered-graph!)
    (let [cluster {:members #{"node-a" "node-b" "node-c"}
                   :confidence 0.8
                   :scope "test"}
          synth-id (emergence/create-synthetic-node! cluster)]
      (is (string? synth-id))
      (is (clojure.string/starts-with? synth-id "synth-"))
      ;; Verify the node exists
      (let [node (synth/get-synthetic synth-id)]
        (is (some? node))
        (is (= 0.8 (:kg-synthetic/confidence node)))
        (is (= "test" (:kg-synthetic/scope node)))
        (is (= #{"node-a" "node-b" "node-c"}
               (set (:kg-synthetic/members node))))))))

(deftest create-synthetic-creates-projection-edges-test
  (testing "Creates :projects-to edges to each member"
    (seed-clustered-graph!)
    (let [members #{"node-a" "node-b"}
          synth-id (emergence/create-synthetic-node!
                    {:members members :confidence 0.6 :scope "test"})]
      (let [projections (synth/get-projections synth-id)]
        (is (= 2 (count projections)))
        (is (= members (set projections)))))))

(deftest create-synthetic-with-custom-type-test
  (testing "Custom type override works"
    (seed-clustered-graph!)
    (let [synth-id (emergence/create-synthetic-node!
                    {:members #{"node-a" "node-b"} :confidence 0.5}
                    {:type :workflow-step})]
      (let [node (synth/get-synthetic synth-id)]
        (is (= :workflow-step (:kg-synthetic/type node)))))))

(deftest create-synthetic-with-custom-label-test
  (testing "Custom label override works"
    (seed-clustered-graph!)
    (let [synth-id (emergence/create-synthetic-node!
                    {:members #{"node-a" "node-b"} :confidence 0.5}
                    {:label "My Custom Cluster"})]
      (let [node (synth/get-synthetic synth-id)]
        (is (= "My Custom Cluster" (:kg-synthetic/label node)))))))

(deftest create-synthetic-auto-derives-type-test
  (testing "Type is auto-derived from structural signatures when sig-index provided"
    (seed-clustered-graph!)
    (let [sig-index (sim/build-signature-index {:scope "test"})
          ;; Cluster 1 members have :implements as dominant outgoing type
          synth-id (emergence/create-synthetic-node!
                    {:members #{"node-a" "node-b" "node-c"}
                     :confidence 0.7
                     :scope "test"}
                    {:sig-index sig-index})]
      (let [node (synth/get-synthetic synth-id)]
        ;; :implements is dominant → :decision-cluster
        (is (= :decision-cluster (:kg-synthetic/type node)))))))

(deftest create-synthetic-default-confidence-test
  (testing "Defaults confidence to 0.5 when not provided"
    (let [synth-id (emergence/create-synthetic-node!
                    {:members #{"m1" "m2"}})]
      (let [node (synth/get-synthetic synth-id)]
        (is (= 0.5 (:kg-synthetic/confidence node)))))))

(deftest create-synthetic-rejects-single-member-test
  (testing "Rejects cluster with fewer than 2 members"
    (is (thrown? AssertionError
                 (emergence/create-synthetic-node!
                  {:members #{"only-one"} :confidence 0.5})))))

;; =============================================================================
;; Deduplication Tests
;; =============================================================================

(deftest detect-deduplicates-existing-test
  (testing "Skips clusters already covered by existing synthetics"
    (seed-clustered-graph!)
    ;; Pre-create a synthetic covering the a-b-c cluster
    (synth/create-synthetic! {:type :semantic-cluster
                              :members #{"node-a" "node-b" "node-c"}
                              :scope "test"})
    (let [clusters (emergence/detect-emergent-clusters
                    {:scope "test" :confidence-threshold 0.3})]
      ;; The a-b-c cluster should be excluded due to overlap
      (let [abc-cluster (first (filter #(and (contains? (:members %) "node-a")
                                             (contains? (:members %) "node-b")
                                             (contains? (:members %) "node-c"))
                                       clusters))]
        (is (nil? abc-cluster)
            "Cluster overlapping with existing synthetic should be excluded")))))

(deftest detect-include-existing-flag-test
  (testing "include-existing flag allows overlapping clusters"
    (seed-clustered-graph!)
    (synth/create-synthetic! {:type :semantic-cluster
                              :members #{"node-a" "node-b" "node-c"}
                              :scope "test"})
    (let [with-existing (emergence/detect-emergent-clusters
                         {:scope "test" :confidence-threshold 0.3
                          :include-existing true})
          without-existing (emergence/detect-emergent-clusters
                            {:scope "test" :confidence-threshold 0.3
                             :include-existing false})]
      (is (>= (count with-existing) (count without-existing))
          "include-existing should return more or equal clusters"))))

;; =============================================================================
;; detect-and-create! Tests
;; =============================================================================

(deftest detect-and-create-basic-test
  (testing "End-to-end detection and creation"
    (seed-clustered-graph!)
    (let [result (emergence/detect-and-create! {:scope "test" :confidence-threshold 0.3})]
      (is (pos? (:detected result)))
      (is (pos? (:created result)))
      (is (vector? (:synth-ids result)))
      (is (= (:created result) (count (:synth-ids result))))
      ;; Verify created nodes exist
      (doseq [sid (:synth-ids result)]
        (is (some? (synth/get-synthetic sid))
            (str "Synthetic " sid " should exist"))))))

(deftest detect-and-create-aborts-under-heap-pressure-test
  (testing "Under heap pressure a non-dry run creates nothing and says why"
    (seed-clustered-graph!)
    (with-redefs [memg/check (fn [& _] {:level :soft :heap-pct 90})]
      (let [result (emergence/detect-and-create! {:scope "test" :confidence-threshold 0.3})]
        (is (= :heap-pressure (:aborted result)))
        (is (zero? (:created result)))
        (is (empty? (synth/get-synthetics-for-member "node-a")))))))

(deftest detect-and-create-dry-run-test
  (testing "Dry run detects but doesn't create"
    (seed-clustered-graph!)
    (let [result (emergence/detect-and-create! {:scope "test" :confidence-threshold 0.3 :dry-run true})]
      (is (pos? (:detected result)))
      (is (= 0 (:created result)))
      (is (empty? (:synth-ids result)))
      ;; Verify no synthetic nodes were created
      (is (empty? (synth/get-all-synthetics))))))

(deftest detect-and-create-idempotent-test
  (testing "Running twice doesn't create duplicates"
    (seed-clustered-graph!)
    (let [_first-run (emergence/detect-and-create!
                     {:confidence-threshold 0.3 :scope "test"})
          second-run (emergence/detect-and-create!
                      {:confidence-threshold 0.3 :scope "test"})]
      ;; Second run should detect 0 or skip all (deduplication)
      (is (= 0 (:created second-run))
          "Second run should not create any new synthetics"))))

;; =============================================================================
;; emergence-report Tests
;; =============================================================================

(deftest emergence-report-structure-test
  (testing "Report has expected structure"
    (seed-clustered-graph!)
    (let [report (emergence/emergence-report {:scope "test" :confidence-threshold 0.3})]
      (is (contains? report :total-nodes))
      (is (contains? report :clusters-detected))
      (is (contains? report :clusters))
      (is (contains? report :existing-synthetics))
      (is (vector? (:clusters report)))
      (is (pos? (:total-nodes report)))
      (is (pos? (:clusters-detected report)))
      (is (= 0 (:existing-synthetics report))))))

(deftest emergence-report-cluster-has-suggestion-test
  (testing "Each cluster in report has suggested type and label"
    (seed-clustered-graph!)
    (let [report (emergence/emergence-report {:scope "test" :confidence-threshold 0.3})]
      (doseq [cluster (:clusters report)]
        (is (keyword? (:suggested-type cluster)))
        (is (string? (:suggested-label cluster)))))))

(deftest emergence-report-empty-graph-test
  (testing "Report handles empty graph gracefully"
    (let [report (emergence/emergence-report {:scope "test"})]
      (is (= 0 (:total-nodes report)))
      (is (= 0 (:clusters-detected report)))
      (is (empty? (:clusters report))))))
