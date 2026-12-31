;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.graph-test
  "Pure function tests for LSP static-analysis inferences.

   All tests use mock data matching lsp-mcp's extraction format.
   No IO, no requiring-resolve — pure computation only."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.lsp-inference.graph :as graph]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

;; =============================================================================
;; Mock Data — matches lsp-mcp.analysis extraction formats
;; =============================================================================

(def ^:private mock-var-defs
  "Mock var-defs with :defined-by markers for defprotocol, defrecord, defmulti, defmethod."
  [;; Protocol definition
   {:ns 'my.protocols :name 'Greetable :file "file://src/my/protocols.clj"
    :row 5 :col 1 :arglists [] :private? false :macro? false
    :defined-by 'clojure.core/defprotocol}
   ;; Protocol method
   {:ns 'my.protocols :name 'greet :file "file://src/my/protocols.clj"
    :row 6 :col 3 :arglists ["[this name]"] :private? false :macro? false
    :defined-by 'clojure.core/defprotocol}
   ;; Record implementing protocol
   {:ns 'my.impl :name 'FriendlyGreeter :file "file://src/my/impl.clj"
    :row 10 :col 1 :arglists [] :private? false :macro? false
    :defined-by 'clojure.core/defrecord}
   ;; Another record in same ns
   {:ns 'my.impl :name 'FormalGreeter :file "file://src/my/impl.clj"
    :row 20 :col 1 :arglists [] :private? false :macro? false
    :defined-by 'clojure.core/defrecord}
   ;; deftype in another ns
   {:ns 'my.types :name 'CachedGreeter :file "file://src/my/types.clj"
    :row 5 :col 1 :arglists [] :private? false :macro? false
    :defined-by 'clojure.core/deftype}
   ;; Regular functions
   {:ns 'my.core :name 'process :file "file://src/my/core.clj"
    :row 10 :col 1 :arglists ["[x]"] :private? false :macro? false
    :defined-by 'clojure.core/defn}
   {:ns 'my.core :name 'helper :file "file://src/my/core.clj"
    :row 20 :col 1 :arglists ["[x y]"] :private? true :macro? false
    :defined-by 'clojure.core/defn}
   {:ns 'my.core :name 'unused-fn :file "file://src/my/core.clj"
    :row 30 :col 1 :arglists ["[]"] :private? false :macro? false
    :defined-by 'clojure.core/defn}
   {:ns 'my.core :name '-main :file "file://src/my/core.clj"
    :row 40 :col 1 :arglists ["[& args]"] :private? false :macro? false
    :defined-by 'clojure.core/defn}
   ;; Macro (should be excluded from dead code)
   {:ns 'my.macros :name 'with-timer :file "file://src/my/macros.clj"
    :row 5 :col 1 :arglists ["[& body]"] :private? false :macro? true
    :defined-by 'clojure.core/defmacro}
   ;; defmulti / defmethod
   {:ns 'my.dispatch :name 'handle :file "file://src/my/dispatch.clj"
    :row 5 :col 1 :arglists ["[event]"] :private? false :macro? false
    :defined-by 'clojure.core/defmulti}
   {:ns 'my.handlers :name 'handle :file "file://src/my/handlers.clj"
    :row 10 :col 1 :arglists ["[event]"] :private? false :macro? false
    :defined-by 'clojure.core/defmethod}])

(def ^:private mock-call-graph
  "Mock call-graph with known fan-in/fan-out patterns."
  [;; process calls helper (2x for different args — distinct edges)
   {:caller-ns 'my.core :caller-fn 'process
    :callee-ns 'my.core :callee-fn 'helper
    :file "file://src/my/core.clj" :row 12}
   ;; process calls greet
   {:caller-ns 'my.core :caller-fn 'process
    :callee-ns 'my.protocols :callee-fn 'greet
    :file "file://src/my/core.clj" :row 13}
   ;; process calls println (impure!)
   {:caller-ns 'my.core :caller-fn 'process
    :callee-ns 'clojure.core :callee-fn 'println
    :file "file://src/my/core.clj" :row 14}
   ;; -main calls process
   {:caller-ns 'my.core :caller-fn '-main
    :callee-ns 'my.core :callee-fn 'process
    :file "file://src/my/core.clj" :row 42}
   ;; handler calls process (fan-in for process = 2)
   {:caller-ns 'my.handlers :caller-fn 'on-event
    :callee-ns 'my.core :callee-fn 'process
    :file "file://src/my/handlers.clj" :row 15}
   ;; Hub function: called by many
   {:caller-ns 'my.a :caller-fn 'fn-a
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/a.clj" :row 5}
   {:caller-ns 'my.b :caller-fn 'fn-b
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/b.clj" :row 5}
   {:caller-ns 'my.c :caller-fn 'fn-c
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/c.clj" :row 5}
   {:caller-ns 'my.d :caller-fn 'fn-d
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/d.clj" :row 5}
   {:caller-ns 'my.e :caller-fn 'fn-e
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/e.clj" :row 5}
   {:caller-ns 'my.f :caller-fn 'fn-f
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/f.clj" :row 5}
   ;; Complex function: calls many things
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.a :callee-fn 'fn-a
    :file "file://src/my/orchestrator.clj" :row 10}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.b :callee-fn 'fn-b
    :file "file://src/my/orchestrator.clj" :row 11}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.c :callee-fn 'fn-c
    :file "file://src/my/orchestrator.clj" :row 12}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.d :callee-fn 'fn-d
    :file "file://src/my/orchestrator.clj" :row 13}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.e :callee-fn 'fn-e
    :file "file://src/my/orchestrator.clj" :row 14}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.f :callee-fn 'fn-f
    :file "file://src/my/orchestrator.clj" :row 15}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.util :callee-fn 'format-str
    :file "file://src/my/orchestrator.clj" :row 16}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.core :callee-fn 'process
    :file "file://src/my/orchestrator.clj" :row 17}
   {:caller-ns 'my.orchestrator :caller-fn 'run-all
    :callee-ns 'my.protocols :callee-fn 'greet
    :file "file://src/my/orchestrator.clj" :row 18}
   ;; Pure function chain
   {:caller-ns 'my.pure :caller-fn 'transform
    :callee-ns 'my.pure :callee-fn 'validate
    :file "file://src/my/pure.clj" :row 10}
   {:caller-ns 'my.pure :caller-fn 'validate
    :callee-ns 'my.pure :callee-fn 'check
    :file "file://src/my/pure.clj" :row 20}])

(def ^:private mock-ns-graph
  "Mock ns-graph with intentional cycles."
  [{:ns 'my.core      :depends-on #{'my.protocols 'my.util} :dependents #{'my.handlers} :internal? true}
   {:ns 'my.protocols :depends-on #{}                        :dependents #{'my.core 'my.impl} :internal? true}
   {:ns 'my.impl      :depends-on #{'my.protocols}           :dependents #{} :internal? true}
   {:ns 'my.util      :depends-on #{}                        :dependents #{'my.core 'my.a 'my.b} :internal? true}
   {:ns 'my.handlers  :depends-on #{'my.core}                :dependents #{} :internal? true}
   ;; Intentional cycle: cycle-a -> cycle-b -> cycle-c -> cycle-a
   {:ns 'my.cycle-a   :depends-on #{'my.cycle-b}             :dependents #{'my.cycle-c} :internal? true}
   {:ns 'my.cycle-b   :depends-on #{'my.cycle-c}             :dependents #{'my.cycle-a} :internal? true}
   {:ns 'my.cycle-c   :depends-on #{'my.cycle-a}             :dependents #{'my.cycle-b} :internal? true}])

;; =============================================================================
;; Protocol Implementation Tests
;; =============================================================================

(deftest test-extract-protocol-impls
  (testing "Extracts protocol implementations from var-defs"
    (let [impls (graph/extract-protocol-impls mock-var-defs)]
      (is (vector? impls))
      ;; Should find implementations (records/types) that reference protocols
      (is (every? #(contains? % :impl-kind) impls))
      (is (every? #(#{:defrecord :deftype :reify} (:impl-kind %)) impls)))))

(deftest test-protocol-implementation-graph
  (testing "Builds protocol implementation graph with edges"
    (let [result (graph/protocol-implementation-graph mock-var-defs)]
      (is (map? result))
      (is (contains? result :protocols))
      (is (contains? result :edges))
      ;; Should find the defprotocol definitions
      (is (some #(= 'Greetable (:name %)) (:protocols result)))
      ;; All edges should be :implements with confidence 1.0
      (doseq [edge (:edges result)]
        (is (= :implements (:relation edge)))
        (is (= 1.0 (:confidence edge)))
        (is (= "hive-knowledge" (:created-by edge)))))))

;; an earlier bug report: without explicit :protocols evidence on an
;; impl var-def, no pair may be invented. The mutant is the old cross join.
(def ^:private gen-plain-var-def
  "A var-def as clojure-lsp emits it: no protocol association at all."
  (gen/hash-map :ns (gen/elements ['a.protos 'b.protos 'c.impl 'd.impl])
                :name (gen/elements ['P 'Q 'R1 'R2 'f])
                :defined-by (gen/elements ['clojure.core/defprotocol
                                           'clojure.core/defrecord
                                           'clojure.core/deftype
                                           'clojure.core/defn])))

(deftrifecta extract-protocol-impls-needs-evidence
  hive-knowledge.lsp-inference.graph/extract-protocol-impls
  {:golden-path "test/golden/lsp-inference/extract-protocol-impls.edn"
   :cases {:plain-lsp mock-var-defs
           :evidence  [{:ns 'my.protocols :name 'Greetable
                        :defined-by 'clojure.core/defprotocol}
                       {:ns 'my.impl :name 'FriendlyGreeter
                        :defined-by 'clojure.core/defrecord
                        :protocols ['my.protocols/Greetable]}
                       {:ns 'my.impl :name 'FormalGreeter
                        :defined-by 'clojure.core/defrecord
                        :protocols ['my.protocols/Missing]}]}
   :gen (gen/vector gen-plain-var-def 0 12)
   :pred empty?
   :num-tests 100
   :mutations [["cross-join"
                (fn [var-defs]
                  (let [protos (for [vd var-defs
                                     :when (= 'clojure.core/defprotocol (:defined-by vd))]
                                 [(str (:ns vd)) (str (:name vd))])]
                    (vec (distinct
                          (for [vd var-defs
                                :when (#{'clojure.core/defrecord 'clojure.core/deftype}
                                       (:defined-by vd))
                                [pns pname] protos
                                :when (not= (str (:ns vd)) pns)]
                            {:protocol-ns (symbol pns) :protocol-name (symbol pname)
                             :impl-ns (:ns vd) :impl-name (:name vd)
                             :impl-kind :defrecord})))))]]
   :assert (fn []
             (is (= [] (graph/extract-protocol-impls mock-var-defs))
                 "plain lsp var-defs carry no pairing, so nothing is paired")
             (is (= [{:protocol-ns 'my.protocols :protocol-name 'Greetable
                      :impl-ns 'my.impl :impl-name 'FriendlyGreeter
                      :impl-kind :defrecord}]
                    (graph/extract-protocol-impls
                     [{:ns 'my.protocols :name 'Greetable
                       :defined-by 'clojure.core/defprotocol}
                      {:ns 'my.impl :name 'FriendlyGreeter
                       :defined-by 'clojure.core/defrecord
                       :protocols ['my.protocols/Greetable]}
                      {:ns 'my.impl :name 'FormalGreeter
                       :defined-by 'clojure.core/defrecord
                       :protocols ['my.protocols/Missing]}]))
                 "declared and defined protocol pairs; an undefined one does not"))})

;; =============================================================================
;; Fan-in/Fan-out Tests
;; =============================================================================

(deftest test-compute-fan-metrics
  (testing "Computes fan-in and fan-out correctly"
    (let [metrics (graph/compute-fan-metrics mock-call-graph)]
      (is (map? metrics))
      ;; process is called by -main, on-event, and run-all (fan-in = 3)
      (is (= 3 (get-in metrics ["ns:my.core/process" :fan-in])))
      ;; process calls helper, greet, println (fan-out = 3)
      (is (= 3 (get-in metrics ["ns:my.core/process" :fan-out])))
      ;; format-str is called by fn-a through fn-f + run-all (fan-in = 7)
      (is (= 7 (get-in metrics ["ns:my.util/format-str" :fan-in])))
      ;; run-all calls 9 things (fan-out = 9)
      (is (= 9 (get-in metrics ["ns:my.orchestrator/run-all" :fan-out]))))))

(deftest test-classify-fan-metrics
  (testing "Classifies functions by fan thresholds"
    (let [metrics    (graph/compute-fan-metrics mock-call-graph)
          classified (graph/classify-fan-metrics metrics)]
      (is (map? classified))
      (is (contains? classified :hotspots))
      (is (contains? classified :hubs))
      (is (contains? classified :complex))
      ;; format-str should be a hub (fan-in > 5)
      (is (some #(= "ns:my.util/format-str" (:key %)) (:hubs classified)))
      ;; run-all should be complex (fan-out > 8)
      (is (some #(= "ns:my.orchestrator/run-all" (:key %)) (:complex classified)))))

  (testing "Custom thresholds work"
    (let [metrics    (graph/compute-fan-metrics mock-call-graph)
          classified (graph/classify-fan-metrics metrics :hub-threshold 2 :complex-threshold 2)]
      ;; With lower thresholds, more functions should be classified
      (is (> (+ (count (:hotspots classified))
                (count (:hubs classified))
                (count (:complex classified)))
             0)))))

(deftest test-classify-fan-metrics-empty
  (testing "Empty call-graph produces empty classifications"
    (let [metrics    (graph/compute-fan-metrics [])
          classified (graph/classify-fan-metrics metrics)]
      (is (empty? (:hotspots classified)))
      (is (empty? (:hubs classified)))
      (is (empty? (:complex classified))))))

;; =============================================================================
;; Tarjan SCC Tests
;; =============================================================================

(deftest test-tarjan-scc-no-cycles
  (testing "DAG produces only singleton SCCs"
    (let [adj  {'a #{'b} 'b #{'c} 'c #{}}
          sccs (graph/tarjan-scc adj)]
      (is (every? #(= 1 (count %)) sccs))
      ;; All nodes should appear
      (is (= #{'a 'b 'c} (reduce into #{} sccs))))))

(deftest test-tarjan-scc-with-cycle
  (testing "Cycle produces SCC with |S| > 1"
    (let [adj  {'a #{'b} 'b #{'c} 'c #{'a}}
          sccs (graph/tarjan-scc adj)]
      ;; Should have exactly one SCC containing all three nodes
      (is (some #(= #{'a 'b 'c} %) sccs)))))

(deftest test-tarjan-scc-mixed
  (testing "Graph with both cyclic and acyclic components"
    (let [adj  {'a #{'b} 'b #{'c} 'c #{'a}  ;; cycle
                'd #{'e} 'e #{}}              ;; no cycle
          sccs (graph/tarjan-scc adj)]
      ;; One SCC with {a, b, c}, two singletons {d}, {e}
      (is (some #(= #{'a 'b 'c} %) sccs))
      (is (some #(= #{'d} %) sccs))
      (is (some #(= #{'e} %) sccs)))))

;; =============================================================================
;; Namespace Cycle Detection Tests
;; =============================================================================

(deftest test-detect-namespace-cycles
  (testing "Detects cycles in namespace graph"
    (let [result (graph/detect-namespace-cycles mock-ns-graph)]
      (is (map? result))
      (is (contains? result :cycles))
      (is (contains? result :cycle-edges))
      ;; Should find the cycle-a/b/c cycle
      (is (some #(= #{'my.cycle-a 'my.cycle-b 'my.cycle-c} %) (:cycles result)))
      ;; Should have cycle edges
      (is (pos? (count (:cycle-edges result)))))))

(deftest test-detect-namespace-cycles-no-cycles
  (testing "No cycles returns empty results"
    (let [acyclic [{:ns 'a :depends-on #{'b} :dependents #{} :internal? true}
                   {:ns 'b :depends-on #{'c} :dependents #{'a} :internal? true}
                   {:ns 'c :depends-on #{} :dependents #{'b} :internal? true}]
          result  (graph/detect-namespace-cycles acyclic)]
      (is (empty? (:cycles result))))))

;; =============================================================================
;; Dead Code Detection Tests
;; =============================================================================

(deftest test-detect-dead-code
  (testing "Detects unused public functions"
    (let [result (graph/detect-dead-code mock-var-defs mock-call-graph)]
      (is (map? result))
      (is (contains? result :dead-vars))
      (is (contains? result :dead-count))
      ;; unused-fn should be detected (fan-in = 0, not entry point)
      (is (some #(= 'unused-fn (:name %)) (:dead-vars result)))
      ;; -main should NOT be detected (entry-point pattern)
      (is (not (some #(= '-main (:name %)) (:dead-vars result))))
      ;; helper is private — should NOT be detected
      (is (not (some #(= 'helper (:name %)) (:dead-vars result))))
      ;; with-timer is a macro — should NOT be detected
      (is (not (some #(= 'with-timer (:name %)) (:dead-vars result)))))))

(deftest test-detect-dead-code-exclude-ns
  (testing "Excludes specified namespaces"
    (let [result (graph/detect-dead-code mock-var-defs mock-call-graph
                                         :exclude-ns #{'my.core})]
      ;; unused-fn is in my.core which is excluded
      (is (not (some #(= 'unused-fn (:name %)) (:dead-vars result)))))))

;; =============================================================================
;; Purity Classification Tests
;; =============================================================================

(deftest test-classify-purity
  (testing "Classifies pure and impure functions"
    (let [result (graph/classify-purity mock-call-graph mock-var-defs)]
      (is (map? result))
      ;; process calls println — should be impure
      (is (= :impure (get-in result ["ns:my.core/process" :purity])))
      ;; -main calls process (transitively impure)
      (is (= :impure (get-in result ["ns:my.core/-main" :purity])))
      ;; Pure functions (transform, validate, check) should be pure
      (is (= :pure (get-in result ["ns:my.pure/transform" :purity])))
      (is (= :pure (get-in result ["ns:my.pure/validate" :purity])))
      (is (= :pure (get-in result ["ns:my.pure/check" :purity]))))))

(deftest test-classify-purity-empty
  (testing "Empty call-graph returns empty map"
    (let [result (graph/classify-purity [] [])]
      (is (empty? result)))))

;; =============================================================================
;; Architecture Layering Tests
;; =============================================================================

(deftest test-validate-layering-conformant
  (testing "Conformant layering returns no violations"
    (let [ns-graph [{:ns 'app.infra.db  :depends-on #{'app.domain.user} :dependents #{} :internal? true}
                    {:ns 'app.domain.user :depends-on #{} :dependents #{'app.infra.db} :internal? true}]
          ;; Rule: domain (lower/inner) should not depend on infra (higher/outer)
          ;; Here only infra depends on domain, which is fine
          rules    [{:name "domain-no-infra"
                     :higher #"app\.infra\..*"
                     :lower  #"app\.domain\..*"}]
          result   (graph/validate-layering ns-graph rules)]
      (is (:conformant? result)))))

(deftest test-validate-layering-violation
  (testing "Layer violation detected"
    (let [ns-graph [{:ns 'app.domain.user :depends-on #{'app.infra.db} :dependents #{} :internal? true}
                    {:ns 'app.infra.db    :depends-on #{} :dependents #{'app.domain.user} :internal? true}]
          ;; Rule: domain (higher) should NOT depend on infra (lower)
          ;; But we define it as: lower layer should not import higher
          ;; Actually the rule is: if ns matches :lower and depends on ns matching :higher, violation
          ;; Here domain depends on infra — to catch this, domain is the "lower" that shouldn't depend on "higher" (infra)
          ;; Wait, re-read the rule definition:
          ;; "A violation occurs when a namespace matching :lower depends on a namespace matching :higher."
          ;; So for "domain should not depend on infra":
          ;; :lower = domain pattern, :higher = infra pattern
          rules    [{:name "domain-no-infra"
                     :higher #"app\.infra\..*"
                     :lower  #"app\.domain\..*"}]
          result   (graph/validate-layering ns-graph rules)]
      (is (not (:conformant? result)))
      (is (= 1 (count (:violations result))))
      (is (= "domain-no-infra" (:rule (first (:violations result))))))))

(deftest test-validate-layering-no-rules
  (testing "No rules means always conformant"
    (let [result (graph/validate-layering mock-ns-graph [])]
      (is (:conformant? result))
      (is (empty? (:violations result))))))
