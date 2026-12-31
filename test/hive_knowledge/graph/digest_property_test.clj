;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.graph.digest-property-test
  "Property-based tests for extracted pure helpers in graph.digest.

   Tests: to-epoch-ms, min-epoch-ms, extract-access-count,
   edge-identity-key, extract-edge-confidence."
  (:require [clojure.test :refer [deftest is]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.generators.kg :as gen-kg]
            [hive-knowledge.graph.digest :as digest]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-epoch-ms
  "Generator for epoch milliseconds (recent-ish timestamps)."
  (gen/large-integer* {:min 1000000000000 :max 2000000000000}))

(def gen-java-date
  "Generator for java.util.Date instances."
  (gen/fmap #(java.util.Date. %) gen-epoch-ms))

(def gen-date-like
  "Generator for various date representations."
  (gen/one-of [gen-epoch-ms gen-java-date]))

(def gen-access-count
  (gen/choose 0 1000))

;; =============================================================================
;; to-epoch-ms — type dispatch correctness
;; =============================================================================

(defspec to-epoch-ms-long-identity 200
  (prop/for-all [ms gen-epoch-ms]
    (= ms (digest/to-epoch-ms ms))))

(defspec to-epoch-ms-java-date-round-trip 200
  (prop/for-all [ms gen-epoch-ms]
    (let [d (java.util.Date. ms)]
      (= ms (digest/to-epoch-ms d)))))

(defspec to-epoch-ms-unrecognized-returns-zero 200
  (prop/for-all [s gen/string-alphanumeric]
    (= 0 (digest/to-epoch-ms s))))

(deftest to-epoch-ms-nil-returns-zero
  (is (= 0 (digest/to-epoch-ms nil))))

;; =============================================================================
;; min-epoch-ms — min semantics
;; =============================================================================

(defspec min-epoch-ms-nil-existing-uses-new 200
  (prop/for-all [ms gen-epoch-ms]
    (= ms (digest/min-epoch-ms nil ms))))

(defspec min-epoch-ms-picks-smaller 200
  (prop/for-all [a gen-epoch-ms
                 b gen-epoch-ms]
    (let [result (digest/min-epoch-ms a b)]
      (<= result (max a (digest/to-epoch-ms b))))))

(defspec min-epoch-ms-commutative 200
  (prop/for-all [a gen-epoch-ms
                 b gen-epoch-ms]
    (= (min a b)
       (digest/min-epoch-ms a b)
       (digest/min-epoch-ms b a))))

(defspec min-epoch-ms-idempotent 200
  (prop/for-all [a gen-epoch-ms]
    (= a (digest/min-epoch-ms a a))))

;; =============================================================================
;; extract-access-count — nil/present
;; =============================================================================

(defspec extract-access-count-with-id-returns-pair 200
  (prop/for-all [id gen-kg/gen-node-id
                 cnt gen-access-count]
    (let [result (digest/extract-access-count {:id id :access-count cnt})]
      (and (some? result)
           (= [id cnt] result)))))

(defspec extract-access-count-prefers-access-count 200
  (prop/for-all [id gen-kg/gen-node-id
                 ac gen-access-count
                 rc gen-access-count]
    (let [[_ cnt] (digest/extract-access-count {:id id :access-count ac :recall-count rc})]
      (= ac cnt))))

(defspec extract-access-count-falls-back-to-recall 200
  (prop/for-all [id gen-kg/gen-node-id
                 rc gen-access-count]
    (let [[_ cnt] (digest/extract-access-count {:id id :recall-count rc})]
      (= rc cnt))))

(defspec extract-access-count-defaults-to-zero 200
  (prop/for-all [id gen-kg/gen-node-id]
    (let [[_ cnt] (digest/extract-access-count {:id id})]
      (= 0 cnt))))

(deftest extract-access-count-nil-id-returns-nil
  (is (nil? (digest/extract-access-count {:access-count 5}))))

;; =============================================================================
;; edge-identity-key — deterministic, consistent
;; =============================================================================

(defspec edge-identity-key-plain-keys 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id
                 rel gen-kg/gen-relation]
    (= [from to rel]
       (digest/edge-identity-key {:from from :to to :relation rel}))))

(defspec edge-identity-key-namespaced-keys 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id
                 rel gen-kg/gen-relation]
    (= [from to rel]
       (digest/edge-identity-key {:kg-edge/from from :kg-edge/to to
                                  :kg-edge/relation rel}))))

(defspec edge-identity-key-deterministic 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id
                 rel gen-kg/gen-relation
                 conf gen-kg/gen-confidence]
    (let [edge {:from from :to to :relation rel :confidence conf}]
      (= (digest/edge-identity-key edge)
         (digest/edge-identity-key edge)))))

;; =============================================================================
;; extract-edge-confidence — round-trip
;; =============================================================================

(defspec extract-edge-confidence-returns-pair 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id
                 rel gen-kg/gen-relation
                 conf gen-kg/gen-confidence]
    (let [edge {:from from :to to :relation rel :confidence conf}
          [k c] (digest/extract-edge-confidence edge)]
      (and (= [from to rel] k)
           (= conf c)))))
