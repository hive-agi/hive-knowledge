(ns hive-knowledge.catchup.kg-traversal-test
  "Tests for pure KG traversal functions.

   Paradigms:
   1. Unit: extract-kg-relations with known contexts
   2. Property-based: extract-kg-relations never crashes on random input
   3. Metamorphic: empty edges in, empty relations out"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.catchup.kg-traversal :as kg-traversal]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-relation
  (gen/elements [:supersedes :depends-on :derived-from :contradicts
                 :implements :refines :co-accessed]))

(def gen-edge
  "Generator for a single KG edge map."
  (gen/let [from (gen/fmap #(str "node-" %) gen/uuid)
            to (gen/fmap #(str "node-" %) gen/uuid)
            relation gen-relation
            confidence (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    {:kg-edge/from from
     :kg-edge/to to
     :kg-edge/relation relation
     :kg-edge/confidence confidence}))

(def gen-edge-list
  "Generator for a list of edges."
  (gen/vector gen-edge 0 10))

(def gen-node-context
  "Generator for a full node context map (incoming + outgoing)."
  (gen/let [in-edges gen-edge-list
            out-edges gen-edge-list]
    {:incoming {:edges in-edges :count (count in-edges)}
     :outgoing {:edges out-edges :count (count out-edges)}}))

;; =============================================================================
;; Unit Tests: extract-kg-relations

(deftest extract-kg-relations-cap-test
  (testing "each relation list capped at max-relations-per-type"
    (let [ctx {:outgoing {:edges (mapv (fn [i] {:kg-edge/relation :depends-on :kg-edge/to (str "n" i)}) (range 20))}
               :incoming {:edges (mapv (fn [i] {:kg-edge/relation :contradicts :kg-edge/from (str "c" i)}) (range 15))}}
          rel (kg-traversal/extract-kg-relations ctx)]
      (is (= 8 kg-traversal/max-relations-per-type))
      (is (= 8 (count (:depends-on rel))))
      (is (= 8 (count (:contradicts rel))))
      (is (every? #(<= (count %) kg-traversal/max-relations-per-type) (vals rel))))))
;; =============================================================================

(deftest extract-kg-relations-empty-context-test
  (testing "empty context returns empty map"
    (is (= {} (kg-traversal/extract-kg-relations {:incoming {:edges []}
                                                   :outgoing {:edges []}})))))

(deftest extract-kg-relations-nil-context-test
  (testing "nil context returns empty map"
    (is (= {} (kg-traversal/extract-kg-relations {:incoming nil :outgoing nil})))))

(deftest extract-kg-relations-outgoing-supersedes-test
  (testing "extracts outgoing supersedes edges"
    (let [ctx {:incoming {:edges []}
               :outgoing {:edges [{:kg-edge/from "a" :kg-edge/to "b"
                                    :kg-edge/relation :supersedes}]}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (= ["b"] (:supersedes result)))
      (is (nil? (:superseded-by result))))))

(deftest extract-kg-relations-incoming-supersedes-test
  (testing "extracts incoming supersedes as superseded-by"
    (let [ctx {:incoming {:edges [{:kg-edge/from "a" :kg-edge/to "b"
                                    :kg-edge/relation :supersedes}]}
               :outgoing {:edges []}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (= ["a"] (:superseded-by result)))
      (is (nil? (:supersedes result))))))

(deftest extract-kg-relations-depends-on-test
  (testing "extracts depends-on and depended-by"
    (let [ctx {:incoming {:edges [{:kg-edge/from "x" :kg-edge/to "me"
                                    :kg-edge/relation :depends-on}]}
               :outgoing {:edges [{:kg-edge/from "me" :kg-edge/to "y"
                                    :kg-edge/relation :depends-on}]}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (= ["y"] (:depends-on result)))
      (is (= ["x"] (:depended-by result))))))

(deftest extract-kg-relations-contradicts-bidirectional-test
  (testing "contradicts merges both directions and deduplicates"
    (let [ctx {:incoming {:edges [{:kg-edge/from "c" :kg-edge/to "me"
                                    :kg-edge/relation :contradicts}]}
               :outgoing {:edges [{:kg-edge/from "me" :kg-edge/to "c"
                                    :kg-edge/relation :contradicts}]}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (= ["c"] (:contradicts result))
          "duplicate from same node deduplicated"))))

(deftest extract-kg-relations-mixed-test
  (testing "extracts multiple relation types from mixed context"
    (let [ctx {:incoming {:edges [{:kg-edge/from "a" :kg-edge/to "me"
                                    :kg-edge/relation :depends-on}]}
               :outgoing {:edges [{:kg-edge/from "me" :kg-edge/to "b"
                                    :kg-edge/relation :supersedes}
                                  {:kg-edge/from "me" :kg-edge/to "c"
                                    :kg-edge/relation :derived-from}]}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (= ["b"] (:supersedes result)))
      (is (= ["c"] (:derived-from result)))
      (is (= ["a"] (:depended-by result))))))

(deftest extract-kg-relations-only-non-empty-keys-test
  (testing "result map omits keys with empty vectors"
    (let [ctx {:incoming {:edges []}
               :outgoing {:edges [{:kg-edge/from "me" :kg-edge/to "b"
                                    :kg-edge/relation :supersedes}]}}
          result (kg-traversal/extract-kg-relations ctx)]
      (is (contains? result :supersedes))
      (is (not (contains? result :depends-on)))
      (is (not (contains? result :contradicts))))))

;; =============================================================================
;; Property-Based Tests
;; =============================================================================

(defspec extract-kg-relations-never-crashes 500
  (prop/for-all [ctx gen-node-context]
    (map? (kg-traversal/extract-kg-relations ctx))))

(defspec extract-kg-relations-values-are-vectors 200
  (prop/for-all [ctx gen-node-context]
    (let [result (kg-traversal/extract-kg-relations ctx)]
      (every? vector? (vals result)))))

(defspec extract-kg-relations-keys-subset 200
  (prop/for-all [ctx gen-node-context]
    (let [result (kg-traversal/extract-kg-relations ctx)
          valid-keys #{:supersedes :superseded-by :depends-on :depended-by
                       :derived-from :contradicts}]
      (every? valid-keys (keys result)))))

;; Metamorphic: empty context always yields empty map
(defspec empty-context-yields-empty-relations 100
  (prop/for-all [_ gen/small-integer]
    (= {} (kg-traversal/extract-kg-relations {:incoming {:edges []}
                                               :outgoing {:edges []}}))))
