;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.graph-property-test
  "Property-based tests for LSP static-analysis inference functions.

   Uses hive-test generators and property macros to verify algebraic
   properties: totality, idempotency, invariant preservation."
  (:require [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-test.properties :as props]
            [hive-knowledge.lsp-inference.graph :as graph]
            [clojure.string]))

;; =============================================================================
;; Domain Generators — LSP data shapes
;; =============================================================================

(def gen-ns-sym
  "Generator for namespace symbols."
  (gen/fmap (fn [[a b]] (symbol (str a "." b)))
            (gen/tuple (gen/elements ["my" "app" "lib" "core" "util" "infra" "domain"])
                       (gen/elements ["core" "impl" "api" "handler" "db" "util" "proto"]))))

(def gen-fn-sym
  "Generator for function name symbols."
  (gen/elements ['process 'handle 'transform 'validate 'parse 'render
                 'execute 'build 'create 'update! 'delete! 'query
                 'init! 'start! 'stop! 'format-str 'helper]))

(def gen-defined-by
  "Generator for :defined-by values."
  (gen/elements ['clojure.core/defn 'clojure.core/defn-
                 'clojure.core/defprotocol 'clojure.core/defrecord
                 'clojure.core/deftype 'clojure.core/defmulti
                 'clojure.core/defmethod 'clojure.core/defmacro
                 'clojure.core/def]))

(def gen-var-def
  "Generator for a single var definition matching lsp-mcp format."
  (gen/let [ns-sym   gen-ns-sym
            fn-sym   gen-fn-sym
            row      (gen/choose 1 500)
            col      (gen/choose 1 80)
            private? gen/boolean
            macro?   gen/boolean
            def-by   gen-defined-by]
    {:ns         ns-sym
     :name       fn-sym
     :file       (str "file://src/" (clojure.string/replace (str ns-sym) "." "/") ".clj")
     :row        row
     :col        col
     :arglists   ["[x]"]
     :private?   private?
     :macro?     macro?
     :defined-by def-by}))

(def gen-var-defs
  "Generator for a vector of var definitions (0-30 entries)."
  (gen/vector gen-var-def 0 30))

(def gen-call-edge
  "Generator for a single call-graph edge."
  (gen/let [caller-ns gen-ns-sym
            caller-fn gen-fn-sym
            callee-ns gen-ns-sym
            callee-fn gen-fn-sym
            row       (gen/choose 1 500)]
    {:caller-ns caller-ns
     :caller-fn caller-fn
     :callee-ns callee-ns
     :callee-fn callee-fn
     :file      (str "file://src/" (clojure.string/replace (str caller-ns) "." "/") ".clj")
     :row       row}))

(def gen-call-graph
  "Generator for a call-graph vector (0-50 edges)."
  (gen/vector gen-call-edge 0 50))

(def gen-ns-entry
  "Generator for a single namespace graph entry."
  (gen/let [ns-sym     gen-ns-sym
            deps       (gen/vector gen-ns-sym 0 5)
            dependents (gen/vector gen-ns-sym 0 5)
            internal?  gen/boolean]
    {:ns          ns-sym
     :depends-on  (set deps)
     :dependents  (set dependents)
     :internal?   internal?}))

(def gen-ns-graph
  "Generator for a namespace graph vector (0-15 entries)."
  (gen/vector gen-ns-entry 0 15))

(def gen-adjacency-map
  "Generator for adjacency maps (for Tarjan SCC)."
  (gen/let [nodes (gen/vector (gen/elements ['a 'b 'c 'd 'e 'f 'g 'h]) 1 8)]
    (let [node-set (set nodes)]
      (gen/fmap
       (fn [edges-per-node]
         (zipmap nodes
                 (map (fn [targets] (set (filter node-set targets)))
                      edges-per-node)))
       (gen/vector (gen/vector (gen/elements nodes) 0 4) (count nodes))))))

;; =============================================================================
;; Totality Properties — functions never throw for valid inputs
;; =============================================================================

(props/defprop-total protocol-graph-total
  graph/protocol-implementation-graph
  gen-var-defs
  {:num-tests 100 :pred map?})

(props/defprop-total compute-fan-metrics-total
  graph/compute-fan-metrics
  gen-call-graph
  {:num-tests 100 :pred map?})

(defspec classify-fan-metrics-total 100
  (prop/for-all [call-graph gen-call-graph
                 hub-t      (gen/choose 1 20)
                 cpx-t      (gen/choose 1 20)]
                (let [metrics    (graph/compute-fan-metrics call-graph)
                      classified (graph/classify-fan-metrics metrics
                                                             :hub-threshold hub-t
                                                             :complex-threshold cpx-t)]
                  (and (map? classified)
                       (vector? (:hotspots classified))
                       (vector? (:hubs classified))
                       (vector? (:complex classified))))))

(props/defprop-total tarjan-scc-total
  graph/tarjan-scc
  gen-adjacency-map
  {:num-tests 100 :pred vector?})

(props/defprop-total detect-ns-cycles-total
  graph/detect-namespace-cycles
  gen-ns-graph
  {:num-tests 100 :pred map?})

(defspec detect-dead-code-total 100
  (prop/for-all [var-defs   gen-var-defs
                 call-graph gen-call-graph]
                (let [result (graph/detect-dead-code var-defs call-graph)]
                  (and (map? result)
                       (vector? (:dead-vars result))
                       (nat-int? (:dead-count result))))))

(defspec classify-purity-total 100
  (prop/for-all [call-graph gen-call-graph
                 var-defs   gen-var-defs]
                (let [result (graph/classify-purity call-graph var-defs)]
                  (map? result))))

(defspec validate-layering-total 100
  (prop/for-all [ns-graph gen-ns-graph]
                (let [result (graph/validate-layering ns-graph [])]
                  (and (map? result)
                       (:conformant? result)
                       (empty? (:violations result))))))

;; =============================================================================
;; Invariant Properties — structural guarantees
;; =============================================================================

(defspec fan-metrics-non-negative 200
  (prop/for-all [call-graph gen-call-graph]
                (let [metrics (graph/compute-fan-metrics call-graph)]
                  (every? (fn [[_ {:keys [fan-in fan-out]}]]
                            (and (nat-int? fan-in) (nat-int? fan-out)))
                          metrics))))

(defspec fan-classification-partitions 100
  (prop/for-all [call-graph gen-call-graph]
                (let [metrics    (graph/compute-fan-metrics call-graph)
                      classified (graph/classify-fan-metrics metrics)
                      all-keys   (into #{} (concat (map :key (:hotspots classified))
                                                   (map :key (:hubs classified))
                                                   (map :key (:complex classified))))]
      ;; No key appears in more than one category
                  (= (count all-keys)
                     (+ (count (:hotspots classified))
                        (count (:hubs classified))
                        (count (:complex classified)))))))

(defspec tarjan-covers-all-nodes 200
  (prop/for-all [adj gen-adjacency-map]
                (let [sccs      (graph/tarjan-scc adj)
                      scc-nodes (reduce into #{} sccs)
                      all-nodes (set (keys adj))]
      ;; Every node in the input appears in exactly one SCC
                  (= all-nodes scc-nodes))))

(defspec tarjan-sccs-disjoint 200
  (prop/for-all [adj gen-adjacency-map]
                (let [sccs (graph/tarjan-scc adj)]
      ;; Sum of SCC sizes = total unique nodes (no overlap)
                  (= (reduce + (map count sccs))
                     (count (reduce into #{} sccs))))))

(defspec protocol-graph-edge-shape 100
  (prop/for-all [var-defs gen-var-defs]
                (let [{:keys [edges]} (graph/protocol-implementation-graph var-defs)]
                  (every? (fn [edge]
                            (and (string? (:from-key edge))
                                 (string? (:to-key edge))
                                 (= :implements (:relation edge))
                                 (= 1.0 (:confidence edge))
                                 (= "hive-knowledge" (:created-by edge))))
                          edges))))

(defspec dead-code-count-matches 100
  (prop/for-all [var-defs   gen-var-defs
                 call-graph gen-call-graph]
                (let [{:keys [dead-vars dead-count]} (graph/detect-dead-code var-defs call-graph)]
                  (= dead-count (count dead-vars)))))

(defspec purity-classification-exhaustive 100
  (prop/for-all [call-graph gen-call-graph
                 var-defs   gen-var-defs]
                (let [result (graph/classify-purity call-graph var-defs)]
      ;; Every entry has a valid purity classification
                  (every? (fn [[_ {:keys [purity reason]}]]
                            (and (#{:pure :impure :unknown} purity)
                                 (string? reason)))
                          result))))

;; =============================================================================
;; Idempotency Properties
;; =============================================================================

(props/defprop-idempotent fan-metrics-idempotent
  (fn [call-graph]
    (let [m (graph/compute-fan-metrics call-graph)]
      (graph/classify-fan-metrics m)))
  gen-call-graph
  {:num-tests 100})

(defspec detect-cycles-idempotent 100
  (prop/for-all [ns-graph gen-ns-graph]
                (let [r1 (graph/detect-namespace-cycles ns-graph)
                      r2 (graph/detect-namespace-cycles ns-graph)]
                  (= r1 r2))))

;; =============================================================================
;; Monotonicity Properties
;; =============================================================================

(defspec more-edges-more-fan 100
  (prop/for-all [cg1 gen-call-graph
                 cg2 gen-call-graph]
                (let [combined (into cg1 cg2)
                      m1       (graph/compute-fan-metrics cg1)
                      m-both   (graph/compute-fan-metrics combined)]
      ;; Fan counts in the combined graph are >= those in the subset
                  (every? (fn [[k {:keys [fan-in fan-out]}]]
                            (and (<= fan-in  (get-in m-both [k :fan-in] 0))
                                 (<= fan-out (get-in m-both [k :fan-out] 0))))
                          m1))))

(defspec no-rules-always-conformant 100
  (prop/for-all [ns-graph gen-ns-graph]
                (:conformant? (graph/validate-layering ns-graph []))))
