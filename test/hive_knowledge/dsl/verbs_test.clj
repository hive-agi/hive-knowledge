(ns hive-knowledge.dsl.verbs-test
  "Coverage for compile-ops — the promoter chain that lets the `operations`
   batch surface use the same bare-op-id shorthand the DSL surface has."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.dsl.verbs :as verbs]))

;; =============================================================================
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;;
;; This file is part of hive-knowledge.
;; =============================================================================

(deftest bare-op-id-resolves-against-declared-ids
  (testing "a node-id param equal to a sibling op's :id becomes a canonical ref"
    (let [ops [{:id "m1" :tool "memory" :command "add" :content "note"}
               {:id "k1" :tool "kg" :command "edge" :from "m1" :to "node-2"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= "$ref:m1.data.id" (:from edge))
          "caller-chosen id resolves — this is the bug that motivated the fn")
      (is (= "node-2" (:to edge))
          "a value naming no op is a literal node id and must survive")))

  (testing "ids come from :id, not from positional synthesis"
    ;; op-ids (used by compile-verbs) would synthesize #{"$0" "$1"} here and
    ;; match neither id, silently leaving :from literal.
    (let [ops [{:id "alpha" :tool "memory" :command "add"}
               {:id "beta" :tool "kg" :command "edge" :from "alpha" :to "x"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= "$ref:alpha.data.id" (:from edge))))))

(deftest resolving-a-ref-also-wires-its-dependency
  (testing "a resolved node ref declares the dependency it just created"
    ;; Without this, validate-ref-deps rejects the batch:
    ;; "Operation 'k1' has $ref to 'm1' but doesn't declare it in depends_on".
    ;; Resolving and wiring are one atomic promotion, not two options.
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "edge" :from "m1" :to "node-2"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= ["m1"] (:depends_on edge)))))

  (testing "an explicit depends_on survives alongside the derived one"
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "m2" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "edge"
                :from "m1" :to "n2" :depends_on ["m2"]}]
          [_ _ edge] (verbs/compile-ops ops)]
      (is (= ["m1" "m2"] (:depends_on edge))
          "derived and declared deps are unioned, not replaced")))

  (testing "an op with no refs gains no dependencies"
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "edge" :from "lit-a" :to "lit-b"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (not (contains? edge :depends_on))))))

(deftest dangling-ref-is-rejected-not-persisted
  (testing "a $-prefixed value naming no declared op marks the op failed"
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "edge" :from "$m1" :to "node-2"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= :dsl/dangling-node-ref (:error edge))
          "$m1 names no op — ids are #{\"m1\" \"k1\"}")
      (is (= {:from "$m1"} (:dangling edge))
          "the offending param is reported so the caller can fix it")))

  (testing "the phantom-hub incident cannot recur: no bare $N leaks through"
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "edge" :from "$1" :to "$0"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= :dsl/dangling-node-ref (:error edge)))
      (is (= {:from "$1" :to "$0"} (:dangling edge))
          "both params are reported, not just the first"))))

(deftest canonical-refs-pass-through-unchanged
  (testing "an already-compiled DSL op is untouched — the fn is safe to apply twice"
    (let [ops [{:id "$0" :tool "memory" :command "add"}
               {:id "$1" :tool "kg" :command "edge"
                :from "$ref:$0.data.id" :to "node-2"}]
          [_ edge] (verbs/compile-ops ops)]
      (is (= "$ref:$0.data.id" (:from edge))))))

(deftest resolution-is-idempotent
  (testing "applying the promoter twice equals applying it once"
    (doseq [ops [[{:id "m1" :tool "memory" :command "add"}
                  {:id "k1" :tool "kg" :command "edge" :from "m1" :to "node-2"}]
                 [{:id "$0" :tool "memory" :command "add"}
                  {:id "$1" :tool "kg" :command "edge" :from "$ref:$0.data.id"}]
                 [{:id "a" :tool "kg" :command "edge" :from "lit-1" :to "lit-2"}]]]
      (let [once  (verbs/compile-ops ops)
            twice (verbs/compile-ops once)]
        (is (= once twice)
            (str "not idempotent for " (pr-str ops)))))))

(deftest prose-params-are-never-rewritten
  (testing "a bare op id inside content is quotation, not a reference"
    (let [ops [{:id "m1" :tool "memory" :command "add"
                :content "the op named m1 explains $0 and m1"}
               {:id "k1" :tool "kg" :command "edge" :from "m1" :to "n2"}]
          [note edge] (verbs/compile-ops ops)]
      (is (= "the op named m1 explains $0 and m1" (:content note))
          "only node-ref-keys are rewritten")
      (is (= "$ref:m1.data.id" (:from edge))))))

(deftest non-string-and-absent-params-are-left-alone
  (testing "nil/absent node-id params do not blow up or get invented"
    (let [ops [{:id "m1" :tool "memory" :command "add"}
               {:id "k1" :tool "kg" :command "traverse" :start_node nil}]
          [_ trav] (verbs/compile-ops ops)]
      (is (nil? (:start_node trav)))
      (is (not (contains? trav :error)))))

  (testing "an empty batch resolves to an empty batch"
    (is (= [] (verbs/compile-ops [])))))
