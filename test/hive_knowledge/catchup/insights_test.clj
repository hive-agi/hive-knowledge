(ns hive-knowledge.catchup.insights-test
  "Tests for KG insights assembly functions.

   Paradigms:
   1. Unit: format-synthetic-summary, enrich-kg-insights
   2. Property-based: format-synthetic-summary never crashes"
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.test.check.clojure-test :refer [defspec]]
            [hive-knowledge.catchup.insights :as insights]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-synthetic-node
  "Generator for raw synthetic node maps (as returned by DataScript)."
  (gen/let [id (gen/fmap #(str "synth-" %) gen/uuid)
            type (gen/elements [:semantic-cluster :co-access :temporal])
            label gen/string-alphanumeric
            members (gen/vector gen/string-alphanumeric 0 20)
            confidence (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false})]
    {:kg-synthetic/id id
     :kg-synthetic/type type
     :kg-synthetic/label label
     :kg-synthetic/members members
     :kg-synthetic/confidence confidence}))

;; =============================================================================
;; Unit Tests: format-synthetic-summary
;; =============================================================================

(deftest format-synthetic-summary-basic-test
  (testing "converts raw synthetic node to summary descriptor"
    (let [raw {:kg-synthetic/id "synth-1"
               :kg-synthetic/type :semantic-cluster
               :kg-synthetic/label "Architecture patterns"
               :kg-synthetic/members ["a" "b" "c"]
               :kg-synthetic/confidence 0.85}
          result (insights/format-synthetic-summary raw)]
      (is (= "synth-1" (:id result)))
      (is (= "semantic-cluster" (:type result)))
      (is (= "Architecture patterns" (:label result)))
      (is (= 3 (:members result)))
      (is (= 0.85 (:confidence result))))))

(deftest format-synthetic-summary-missing-id-fallback-test
  (testing "falls back to :db/id when :kg-synthetic/id is missing"
    (let [raw {:db/id 42
               :kg-synthetic/type :co-access
               :kg-synthetic/label "related"
               :kg-synthetic/members []
               :kg-synthetic/confidence 0.5}
          result (insights/format-synthetic-summary raw)]
      (is (= 42 (:id result))))))

(deftest format-synthetic-summary-nil-members-test
  (testing "nil members counted as 0"
    (let [raw {:kg-synthetic/id "x"
               :kg-synthetic/type :temporal
               :kg-synthetic/label "label"
               :kg-synthetic/members nil
               :kg-synthetic/confidence 0.3}
          result (insights/format-synthetic-summary raw)]
      (is (= 0 (:members result))))))

(deftest format-synthetic-summary-nil-type-test
  (testing "nil type results in nil string"
    (let [raw {:kg-synthetic/id "x"
               :kg-synthetic/type nil
               :kg-synthetic/label "label"
               :kg-synthetic/members []
               :kg-synthetic/confidence 0.1}
          result (insights/format-synthetic-summary raw)]
      (is (nil? (:type result))))))

;; =============================================================================
;; Unit Tests: enrich-kg-insights
;; =============================================================================

(deftest enrich-kg-insights-nil-test
  (testing "nil insights returns nil"
    (is (nil? (insights/enrich-kg-insights nil)))))

(deftest enrich-kg-insights-no-enrichable-keys-test
  (testing "insights without enrichable keys pass through unchanged"
    (let [input {:edge-count 42 :by-relation {:co-accessed 100}}]
      (is (= input (insights/enrich-kg-insights input))))))

(deftest enrich-kg-insights-empty-enrichable-keys-test
  (testing "empty enrichable key vectors pass through"
    (let [input {:edge-count 10
                 :session-derived []
                 :related-decisions []}]
      (is (= input (insights/enrich-kg-insights input))))))

;; =============================================================================
;; Property-Based Tests
;; =============================================================================

(defspec format-synthetic-summary-never-crashes 500
  (prop/for-all [node gen-synthetic-node]
    (let [result (insights/format-synthetic-summary node)]
      (and (map? result)
           (contains? result :id)
           (contains? result :members)
           (contains? result :confidence)))))

(defspec format-synthetic-summary-members-non-negative 200
  (prop/for-all [node gen-synthetic-node]
    (>= (:members (insights/format-synthetic-summary node)) 0)))

(defspec enrich-kg-insights-preserves-edge-count 200
  (prop/for-all [edge-count gen/nat]
    (let [input {:edge-count edge-count}
          result (insights/enrich-kg-insights input)]
      (= edge-count (:edge-count result)))))
