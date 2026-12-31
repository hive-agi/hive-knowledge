;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.dsl.node-ref-test
  "Trifecta for the node-reference domain and the DSL compile pipeline.

   The property + mutation facets are SYNTHESIZED from the malli schemas by
   hive-schemas.test — no hand-written generator, oracle, or mutant. The schema
   is the single source: tighten `SafeNodeIdParam` and the tests tighten with it.

   Hand-written below only what a schema cannot state:
     - the classification table (which variant a given string maps to)
     - rule ORDER, which is a contract, not a shape
     - the compile pipeline through an injected ISentenceParser (DIP)

   Regression anchor: unresolved `$N` placeholders were once written to the KG as
   literal node ids, minting phantom hubs ($1 accumulated 52 edges)."
  (:require [clojure.test :refer [deftest testing is]]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-knowledge.dsl.node-ref :as nref]
            [hive-knowledge.dsl.verbs :as dv]
            [hive-knowledge.agent.multi-batch :as mb]))

(def ^:private ids #{"$0" "$1"})

;; ============================================================================
;; Schema-synthesized — property + mutation, generated from the malli schemas
;; ============================================================================

;; THE THEOREM: for every resolvable NodeRef, render produces a param that is
;; safe to persist — a concrete id or a canonical $ref, never a bare placeholder.
;; Conformance to SafeNodeIdParam IS that statement, and the mutation facet
;; proves the assertion actually catches a broken render.
;; :mutation false — the corruption engine derives mutants from a schema's map
;; ENTRIES, and SafeNodeIdParam is a scalar :and, so it yields none (the
;; -mutants-present guard fails loud rather than pretending). The mutation teeth
;; are supplied by hand below, where they can be made meaningful.
(hst/deftrifecta-from-schema render-safety
  hive-knowledge.dsl.node-ref/render
  {:in       nref/ResolvableNodeRef
   :out      nref/SafeNodeIdParam
   :rel      (fn [in out]
               (case (:adt/variant in)
                 :node-ref/literal   (= out (:value in))
                 :node-ref/canonical (= out (:ref in))
                 :node-ref/bare-op   (and (str/starts-with? out "$ref:")
                                          (str/ends-with? out ".id"))))
   :mutation false
   :num-tests 200})

;; Would the conformance oracle actually CATCH a broken render? Each mutant is a
;; plausible way to reintroduce the incident.
(mut/deftest-mutations render-mutations-are-caught
  hive-knowledge.dsl.node-ref/render
  [["identity — the original bug: emit the placeholder verbatim"
    (fn [ref] (or (:value ref) (:op-id ref) (:ref ref)))]
   ["forgets the $ref: prefix"
    (fn [ref] (if (= :node-ref/bare-op (:adt/variant ref))
                (str (:op-id ref) ".id")
                (or (:value ref) (:ref ref))))]]
  (fn []
    (let [safe? (m/validator nref/SafeNodeIdParam)]
      (doseq [ref [(nref/node-ref :node-ref/bare-op {:op-id "$0"})]]
        (is (safe? (nref/render ref))
            "a bare-op ref must render to a persistable param")))))

;; A dangling ref is exactly what `dangling?` must recognize — positive from the
;; schema's generator, negative from its schema-corruptions.
(hst/deftrifecta-predicate dangling-detection
  hive-knowledge.dsl.node-ref/dangling?
  {:schema nref/DanglingNodeRef})

;; ============================================================================
;; Unit — the classification table (a schema cannot say WHICH variant)
;; ============================================================================

(deftest classify-covers-the-four-variants
  (testing "a declared op id is the bare-op sugar"
    (is (= :node-ref/bare-op (:adt/variant (nref/classify "$0" ids)))))
  (testing "an explicit $ref is canonical — passed through untouched"
    (is (= :node-ref/canonical (:adt/variant (nref/classify "$ref:$0.id" ids)))))
  (testing "a $-value naming no op in the paragraph is dangling"
    (is (= :node-ref/dangling (:adt/variant (nref/classify "$99" ids))))
    (is (= :node-ref/dangling (:adt/variant (nref/classify "$mem" ids)))))
  (testing "anything else is a concrete node id"
    (is (= :node-ref/literal (:adt/variant (nref/classify "20260711-abc" ids))))
    (is (= :node-ref/literal (:adt/variant (nref/classify "node-2" ids))))))

(deftest render-expands-only-the-sugar
  (is (= "$ref:$0.data.id" (nref/render (nref/classify "$0" ids)))
      "bare op id expands to the canonical ref, path .data.id (envelope addressing)")
  (is (= "$ref:$1.id" (nref/render (nref/classify "$ref:$1.id" ids)))
      "an already-canonical ref is idempotent under render")
  (is (= "node-2" (nref/render (nref/classify "node-2" ids)))
      "a literal id is returned verbatim"))

(deftest rendered-sugar-resolves-against-the-executor-envelope
  (testing "render's path must navigate the op-result ENVELOPE to the created id"
    (let [entry-id "20260713114500-cafebabe"
          envelope {:id      "$0"
                    :tool    "memory"
                    :command "add"
                    :success true
                    :result  {:type "text" :text "{}"}
                    :data    {:id entry-id :type "note"}}
          rendered (nref/render (nref/classify "$0" ids))]
      (is (= entry-id (mb/resolve-refs-in-value rendered {"$0" envelope}))
          "the envelope's :id is the OP id — the entry id lives at :data :id"))))

(deftest rule-order-is-the-contract
  (testing "BareOpRefRule must win over DanglingRule, else every $0 reads as garbage"
    (let [reordered [(nref/->CanonicalRefRule)
                     (nref/->DanglingRule)      ;; deliberately mis-ordered
                     (nref/->BareOpRefRule)
                     (nref/->LiteralRule)]]
      (is (= :node-ref/dangling
             (:adt/variant (nref/classify "$0" ids reordered)))
          "with Dangling first the sugar is swallowed — this is why order is documented"))))

(hst/deftrifecta-from-schema classify-law
  hive-knowledge.dsl.node-ref/classify
  {:in        [:cat [:enum "$0" "$1" "$7" "$ref:$0.data.id" "node-a" "20260101-x" "$"]
               [:set [:enum "$0" "$1" "op-a"]]]
   :out       [:map [:adt/variant [:enum :node-ref/literal :node-ref/bare-op
                                   :node-ref/canonical :node-ref/dangling]]]
   ;; canonical > declared op > other $-placeholder > literal, in that order
   :rel       (fn [[v ops] out]
                (= (:adt/variant out)
                   (cond (str/starts-with? v "$ref:") :node-ref/canonical
                         (contains? ops v)            :node-ref/bare-op
                         (str/starts-with? v "$")     :node-ref/dangling
                         :else                        :node-ref/literal)))
   :num-tests 200})

(deftest chain-is-open-for-extension
  (testing "a new rule composes without touching classify (OCP)"
    (let [always-dangling (reify nref/INodeRefRule
                            (-classify [_ v _] (nref/node-ref :node-ref/dangling {:value v})))
          rules           (cons always-dangling nref/default-rules)]
      (is (= :node-ref/dangling (:adt/variant (nref/classify "node-2" ids rules)))))))

;; ============================================================================
;; Contract — compile-verbs over an injected parser (no classpath reach)
;; ============================================================================

(defn- stub-parser
  "ISentenceParser double: params pass through, verb recorded. The port exists so
   this test needs neither hive-mcp nor a REPL."
  []
  (reify dv/ISentenceParser
    (-parse [_ sentences]
      (mapv (fn [[verb params]] (assoc params :verb verb)) sentences))))

(deftest compile-expands-sugar-and-wires-the-dependency
  (let [[add edge] (dv/compile-verbs [["m+" {:c "note"}]
                                      ["k>" {:from "$0" :to "node-2"}]]
                                     (stub-parser))]
    (is (= "$0" (:id add)))
    (is (= "$ref:$0.data.id" (:from edge)) "bare op id became a canonical ref")
    (is (= "node-2" (:to edge))       "the literal endpoint is untouched")
    (is (= ["$0"] (:depends_on edge)) "the ref auto-wires the dependency")))

(deftest compile-rejects-a-dangling-ref-instead-of-persisting-it
  (let [[op] (dv/compile-verbs [["k>" {:from "$99" :to "n2"}]] (stub-parser))]
    (is (= :dsl/dangling-node-ref (:error op)))
    (is (= {:from "$99"} (:dangling op)))
    (is (nil? (:depends_on op)) "a rejected op declares no dependencies")))

(deftest compile-never-touches-content
  (testing "a literal $0 in prose is not a node ref"
    (let [[op] (dv/compile-verbs [["m+" {:content "costs $0 to run"}]] (stub-parser))]
      (is (= "costs $0 to run" (:content op)))
      (is (nil? (:error op))))))

(deftest unavailable-parser-marks-every-sentence
  (testing "the boundary degrades loudly when hive-mcp is absent"
    (let [[op] (dv/compile-verbs [["m+" {:c "x"}]] (dv/->UnavailableParser))]
      (is (= :parse-dsl-not-available (:error op)))
      (is (= "$0" (:id op))))))