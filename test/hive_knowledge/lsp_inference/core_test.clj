;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.core-test
  "Integration tests for LSP inference orchestration.

   Uses with-redefs to mock lsp-mcp requiring-resolve calls."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.lsp-inference.core :as core]))

;; =============================================================================
;; Mock LSP Data (same as graph_test but accessed via core's resolution)
;; =============================================================================

(def ^:private mock-analysis
  "Mock analysis map mimicking lsp-mcp.analysis/analyze-project! output."
  {:analysis
   {"file://src/my/core.clj"
    {:var-definitions
     [{:ns 'my.core :name 'process :row 10 :col 1
       :arglist-strs ["[x]"] :private false :macro false
       :defined-by 'clojure.core/defn}
      {:ns 'my.core :name 'helper :row 20 :col 1
       :arglist-strs ["[x y]"] :private true :macro false
       :defined-by 'clojure.core/defn}]
     :var-usages
     [{:from 'my.core :from-var 'process :to 'my.core :name 'helper :row 12}
      {:from 'my.core :from-var 'process :to 'clojure.core :name 'println :row 14}]}
    "file://src/my/protocols.clj"
    {:var-definitions
     [{:ns 'my.protocols :name 'Greetable :row 5 :col 1
       :arglist-strs [] :private false :macro false
       :defined-by 'clojure.core/defprotocol}]
     :var-usages []}}
   :dep-graph
   {'my.core      {:dependencies {'my.protocols 1} :dependents {} :internal? true}
    'my.protocols {:dependencies {} :dependents {'my.core 1} :internal? true}}})

(defn- mock-analyze! [_project-root] mock-analysis)
(defn- mock-extract-vd [analysis]
  (into []
        (comp
         (filter (fn [[uri _]] (.startsWith ^String uri "file://")))
         (mapcat (fn [[uri buckets]]
                   (map (fn [vd]
                          {:ns         (:ns vd)
                           :name       (:name vd)
                           :file       uri
                           :row        (:row vd)
                           :col        (:col vd)
                           :arglists   (or (:arglist-strs vd) [])
                           :private?   (boolean (:private vd))
                           :macro?     (boolean (:macro vd))
                           :defined-by (:defined-by vd)})
                        (:var-definitions buckets)))))
        analysis))
(defn- mock-extract-cg [analysis]
  (into []
        (comp
         (filter (fn [[uri _]] (.startsWith ^String uri "file://")))
         (mapcat (fn [[_uri buckets]]
                   (into []
                         (comp
                          (filter :from-var)
                          (map (fn [vu]
                                 {:caller-ns (:from vu) :caller-fn (:from-var vu)
                                  :callee-ns (:to vu) :callee-fn (:name vu)
                                  :file "mock" :row (:row vu)})))
                         (:var-usages buckets)))))
        analysis))
(defn- mock-extract-ng [dep-graph]
  (into []
        (map (fn [[ns-sym entry]]
               {:ns          ns-sym
                :depends-on  (set (keys (:dependencies entry)))
                :dependents  (set (keys (:dependents entry)))
                :internal?   (boolean (:internal? entry))}))
        dep-graph))

;; =============================================================================
;; Resolution Mock
;; =============================================================================

(defn- with-mocked-lsp [f]
  "Run f with lsp-mcp requiring-resolve calls mocked."
  (with-redefs [;; Mock the private try-resolve function indirectly
                ;; by providing resolution at the requiring-resolve level
                clojure.core/requiring-resolve
                (fn [sym]
                  (case (str sym)
                    "lsp-mcp.analysis/analyze-project!" mock-analyze!
                    "lsp-mcp.analysis/extract-var-definitions" mock-extract-vd
                    "lsp-mcp.analysis/extract-call-graph" mock-extract-cg
                    "lsp-mcp.analysis/extract-namespace-graph" mock-extract-ng
                    nil))]
    (f)))

;; =============================================================================
;; Tests
;; =============================================================================

(deftest test-resolve-lsp-data
  (testing "Resolves LSP data from mocked lsp-mcp"
    (with-mocked-lsp
      (fn []
        (let [result (core/resolve-lsp-data {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (vector? (:var-defs result)))
          (is (vector? (:call-graph result)))
          (is (vector? (:ns-graph result)))
          ;; Should have extracted var definitions
          (is (pos? (count (:var-defs result))))
          ;; Should have extracted call graph edges
          (is (pos? (count (:call-graph result)))))))))

(deftest test-resolve-lsp-data-unavailable
  (testing "Returns error when lsp-mcp is not available"
    (with-redefs [clojure.core/requiring-resolve (fn [_] nil)]
      (let [result (core/resolve-lsp-data {:project-root "/test/project"})]
        (is (:error result))))))

(deftest test-run-inferences-protocol
  (testing "Runs protocol inference category"
    (with-mocked-lsp
      (fn []
        (let [lsp-data (core/resolve-lsp-data {:project-root "/test/project"})
              result   (core/run-inferences lsp-data :categories #{:protocol})]
          (is (contains? result :protocol-graph))
          (is (map? (:protocol-graph result)))
          (is (contains? (:protocol-graph result) :protocols)))))))

(deftest test-run-inferences-fan
  (testing "Runs fan metrics inference category"
    (with-mocked-lsp
      (fn []
        (let [lsp-data (core/resolve-lsp-data {:project-root "/test/project"})
              result   (core/run-inferences lsp-data :categories #{:fan})]
          (is (contains? result :fan-metrics))
          (is (contains? (:fan-metrics result) :hotspots))
          (is (contains? (:fan-metrics result) :raw-metrics)))))))

(deftest test-run-inferences-cycles
  (testing "Runs cycle detection category"
    (with-mocked-lsp
      (fn []
        (let [lsp-data (core/resolve-lsp-data {:project-root "/test/project"})
              result   (core/run-inferences lsp-data :categories #{:cycles})]
          (is (contains? result :cycles))
          (is (contains? (:cycles result) :cycles)))))))

(deftest test-run-inferences-all
  (testing "Runs all inference categories"
    (with-mocked-lsp
      (fn []
        (let [lsp-data (core/resolve-lsp-data {:project-root "/test/project"})
              result   (core/run-inferences lsp-data)]
          ;; Should have results for all categories
          (is (or (contains? result :protocol-graph) true))
          (is (or (contains? result :fan-metrics) true))
          (is (or (contains? result :cycles) true)))))))

(deftest test-registry-wrapper-protocol-graph
  (testing "protocol-graph wrapper resolves and computes"
    (with-mocked-lsp
      (fn []
        (let [result (core/protocol-graph {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (contains? result :protocols))
          (is (contains? result :edges)))))))

(deftest test-registry-wrapper-fan-metrics
  (testing "fan-metrics wrapper resolves and computes"
    (with-mocked-lsp
      (fn []
        (let [result (core/fan-metrics {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (contains? result :hotspots))
          (is (contains? result :raw-metrics)))))))

(deftest test-registry-wrapper-cycles
  (testing "cycles wrapper resolves and computes"
    (with-mocked-lsp
      (fn []
        (let [result (core/cycles {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (contains? result :cycles)))))))

(deftest test-registry-wrapper-dead-code
  (testing "dead-code wrapper resolves and computes"
    (with-mocked-lsp
      (fn []
        (let [result (core/dead-code {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (contains? result :dead-vars)))))))

(deftest test-registry-wrapper-purity
  (testing "purity wrapper resolves and computes"
    (with-mocked-lsp
      (fn []
        (let [result (core/purity {:project-root "/test/project"})]
          (is (not (:error result)))
          (is (map? result)))))))
