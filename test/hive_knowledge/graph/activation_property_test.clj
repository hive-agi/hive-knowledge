;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.graph.activation-property-test
  "Property-based tests for extracted pure functions in graph.activation.

   Tests algebraic properties: idempotency, totality, invariants,
   commutativity, and round-trip consistency for edge normalization,
   threshold filtering, cluster building, and edge annotation."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.generators.kg :as gen-kg]
            [hive-knowledge.graph.activation :as act]))

;; =============================================================================
;; Generators
;; =============================================================================

(def gen-edge-plain
  "Generator for plain-key edge maps."
  (gen/let [from gen-kg/gen-node-id
            to gen-kg/gen-node-id
            relation gen-kg/gen-relation
            confidence gen-kg/gen-confidence]
    {:from from :to to :relation relation :confidence confidence}))

(def gen-edge-namespaced
  "Generator for namespaced-key edge maps (as from Datascript)."
  (gen/let [from gen-kg/gen-node-id
            to gen-kg/gen-node-id
            relation gen-kg/gen-relation
            confidence gen-kg/gen-confidence]
    {:kg-edge/from from :kg-edge/to to
     :kg-edge/relation relation :kg-edge/confidence confidence}))

(def gen-edge-any
  "Generator for edge maps with either plain or namespaced keys."
  (gen/one-of [gen-edge-plain gen-edge-namespaced]))

(def gen-activation-map
  "Generator for {node-id score} maps."
  (gen/let [entries (gen/vector
                     (gen/tuple gen-kg/gen-node-id
                                (gen/double* {:min 0.0 :max 1.0
                                              :NaN? false :infinite? false}))
                     1 20)]
    (into {} entries)))

(def gen-min-score
  "Generator for threshold scores."
  (gen/double* {:min 0.0 :max 1.0 :NaN? false :infinite? false}))

;; =============================================================================
;; edge-endpoints — totality & consistency
;; =============================================================================

(defspec edge-endpoints-always-returns-pair 500
  (prop/for-all [edge gen-edge-any]
    (let [[from to] (act/edge-endpoints edge)]
      (and (some? from) (some? to)))))

(defspec edge-endpoints-plain-keys 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id]
    (= [from to] (act/edge-endpoints {:from from :to to}))))

(defspec edge-endpoints-namespaced-keys 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id]
    (= [from to] (act/edge-endpoints {:kg-edge/from from :kg-edge/to to}))))

;; =============================================================================
;; edge-relation / edge-confidence — defaults
;; =============================================================================

(defspec edge-relation-defaults-to-unknown 100
  (prop/for-all [from gen-kg/gen-node-id]
    (= :unknown (act/edge-relation {:from from}))))

(defspec edge-confidence-defaults-to-half 100
  (prop/for-all [from gen-kg/gen-node-id]
    (= 0.5 (act/edge-confidence {:from from}))))

(defspec edge-confidence-extracts-value 200
  (prop/for-all [conf gen-kg/gen-confidence]
    (= conf (act/edge-confidence {:confidence conf}))))

;; =============================================================================
;; above-threshold? — monotonicity & boundary
;; =============================================================================

(defspec above-threshold-score-equals-min 200
  (prop/for-all [score gen-min-score
                 node-id gen-kg/gen-node-id]
    (true? (act/above-threshold? score [node-id score]))))

(defspec above-threshold-higher-always-passes 200
  (prop/for-all [min-score gen-min-score
                 node-id gen-kg/gen-node-id
                 delta (gen/double* {:min 0.0 :max 1.0
                                     :NaN? false :infinite? false})]
    (act/above-threshold? min-score [node-id (+ min-score delta)])))

(defspec below-threshold-fails 200
  (prop/for-all [min-score (gen/double* {:min 0.01 :max 1.0
                                          :NaN? false :infinite? false})
                 node-id gen-kg/gen-node-id]
    (let [score (- min-score 0.001)]
      (when (pos? score)
        (not (act/above-threshold? min-score [node-id score]))))))

;; =============================================================================
;; threshold-subgraph — subset invariant, ordering, cap
;; =============================================================================

(defspec threshold-subgraph-is-subset 200
  (prop/for-all [amap gen-activation-map
                 min-score gen-min-score]
    (let [result (act/threshold-subgraph amap min-score)]
      (every? #(contains? amap (key %)) result))))

(defspec threshold-subgraph-all-above-min 200
  (prop/for-all [amap gen-activation-map
                 min-score gen-min-score]
    (let [result (act/threshold-subgraph amap min-score)]
      (every? #(>= (double (val %)) (double min-score)) result))))

(defspec threshold-subgraph-cap-respected 200
  (prop/for-all [amap gen-activation-map
                 min-score gen-min-score
                 max-nodes (gen/choose 1 10)]
    (let [result (act/threshold-subgraph amap min-score max-nodes)]
      (<= (count result) max-nodes))))

(defspec threshold-subgraph-idempotent 200
  (prop/for-all [amap gen-activation-map
                 min-score gen-min-score]
    (let [result (act/threshold-subgraph amap min-score)]
      (= result (act/threshold-subgraph result min-score)))))

;; =============================================================================
;; both-endpoints-active? — set membership
;; =============================================================================

(defspec both-active-when-both-in-set 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id]
    (act/both-endpoints-active? #{from to}
                                {:from from :to to})))

(defspec not-active-when-from-missing 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id]
    (not (act/both-endpoints-active? #{to}
                                     {:from from :to to}))))

(defspec not-active-when-to-missing 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id]
    (not (act/both-endpoints-active? #{from}
                                     {:from from :to to}))))

;; =============================================================================
;; annotate-edge-activation — enrichment preserves original fields
;; =============================================================================

(defspec annotate-preserves-original-keys 200
  (prop/for-all [edge gen-edge-any
                 amap gen-activation-map]
    (let [annotated (act/annotate-edge-activation amap edge)]
      (every? (fn [[k v]] (= v (get annotated k))) edge))))

(defspec annotate-adds-activation-scores 200
  (prop/for-all [edge gen-edge-any]
    (let [amap {}
          annotated (act/annotate-edge-activation amap edge)]
      (and (= 0.0 (:activation-from annotated))
           (= 0.0 (:activation-to annotated))))))

(defspec annotate-uses-activation-map-scores 200
  (prop/for-all [from gen-kg/gen-node-id
                 to gen-kg/gen-node-id
                 score-from gen-min-score
                 score-to gen-min-score]
    (let [edge {:from from :to to}
          amap {from score-from to score-to}
          annotated (act/annotate-edge-activation amap edge)]
      (and (= score-from (:activation-from annotated))
           (= score-to (:activation-to annotated))))))

;; =============================================================================
;; build-cluster-descriptor — structural invariants
;; =============================================================================

(defspec cluster-descriptor-size-matches-members 200
  (prop/for-all [members (gen/vector (gen/tuple gen-kg/gen-node-id
                                                (gen/return :label-a))
                                     1 10)]
    (let [amap (into {} (map (fn [[nid _]] [nid 0.5]) members))
          desc (act/build-cluster-descriptor amap [:label-a members])]
      (= (:size desc) (count members)))))

(defspec cluster-descriptor-nodes-have-scores 200
  (prop/for-all [node-ids (gen/vector gen-kg/gen-node-id 1 5)]
    (let [amap (zipmap node-ids (repeat 0.42))
          members (mapv (fn [nid] [nid :cluster-x]) node-ids)
          desc (act/build-cluster-descriptor amap [:cluster-x members])]
      (every? #(= 0.42 (:score %)) (:nodes desc)))))

;; =============================================================================
;; build-weighted-adjacency — bidirectionality & weight bounds
;; =============================================================================

(defspec adjacency-is-bidirectional 200
  (prop/for-all [edge gen-edge-any]
    (let [adj (act/build-weighted-adjacency [edge])
          [from to] (act/edge-endpoints edge)]
      (and (some #(= to (:target %)) (get adj from))
           (some #(= from (:target %)) (get adj to))))))

(defspec adjacency-weights-non-negative 200
  (prop/for-all [edges (gen/vector gen-edge-any 1 10)]
    (let [adj (act/build-weighted-adjacency edges)]
      (every? (fn [[_ neighbors]]
                (every? #(>= (:weight %) 0.0) neighbors))
              adj))))

;; =============================================================================
;; relation-weight — range invariant
;; =============================================================================

(defspec relation-weight-in-range 200
  (prop/for-all [rel gen-kg/gen-relation]
    (let [w (act/relation-weight rel)]
      (and (>= w 0.0) (<= w 1.0)))))

