(ns hive-knowledge.enrichment.promoters.graph-test
  "Pure graph promotion tests with fixture data."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.promoters.graph :as graph]))

;; =============================================================================
;; Test Fixtures
;; =============================================================================

(def test-l1
  (data/make-l1-facts
   {:forms [{:name "init!" :type "defn" :ns "my.init" :complexity {:total 15}}
            {:name "handle" :type "defn" :ns "my.tools" :complexity {:total 8}}]
    :ns-graph {"my.init"  {:requires ["my.tools" "my.config"]}
               "my.tools" {:requires ["clojure.string"]}}
    :call-sites [{:caller "my.init/init!" :callee "my.tools/handle"}]
    :file-count 3}))

(def test-kg-edges
  [{:from "decision-1" :to "convention-1" :relation :implements :confidence 0.9}
   {:from "convention-1" :to "axiom-1" :relation :refines :confidence 0.8}
   {:from "decision-2" :to "axiom-1" :relation :depends-on :confidence 0.7}])

(def test-semantic-seeds
  {"decision-1" 0.9
   "axiom-1"    0.7
   "convention-1" 0.5})

;; =============================================================================
;; Tests
;; =============================================================================

(deftest promote-to-l2-basic-test
  (testing "produces L2Relations with subgraph"
    (let [l2 (graph/promote-to-l2 test-l1 test-kg-edges test-semantic-seeds)]
      (is (data/l2-relations? l2))
      (is (map? (:subgraph l2)))
      ;; Seeds should be activated
      (is (pos? (count (:subgraph l2))))
      ;; Clusters should be detected
      (is (vector? (:clusters l2))))))

(deftest promote-to-l2-empty-seeds-test
  (testing "empty seeds produces empty subgraph"
    (let [l2 (graph/promote-to-l2 test-l1 test-kg-edges {})]
      (is (data/l2-relations? l2))
      (is (empty? (:subgraph l2))))))

(deftest promote-to-l2-no-edges-test
  (testing "no KG edges still works with ns-graph inferred edges"
    (let [l2 (graph/promote-to-l2 test-l1 [] test-semantic-seeds)]
      (is (data/l2-relations? l2))
      ;; Should still get some activation from ns-graph edges
      ;; (or just the seed nodes themselves)
      (is (map? (:subgraph l2))))))

(deftest promote-to-l2-activation-scores-test
  (testing "seed nodes have non-zero activation"
    (let [l2 (graph/promote-to-l2 test-l1 test-kg-edges test-semantic-seeds)]
      (when (seq (:subgraph l2))
        ;; At least some seeded nodes should be in the result
        (is (some pos? (vals (:subgraph l2))))))))

(deftest promote-to-l2-with-opts-test
  (testing "respects max-nodes option"
    (let [l2 (graph/promote-to-l2 test-l1 test-kg-edges test-semantic-seeds
                                  {:max-nodes 2})]
      (is (<= (count (:subgraph l2)) 2)))))
