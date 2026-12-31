;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.dsl.param-domain-test
  "Trifecta for the param-addressability domain + the quotation theorems over
   the compile and executor strata.

   Schema-synthesized facets come from hive-schemas.test; hand-written below is
   only what a schema cannot state: the role table, the cross-stratum theorems
   (prose is quotation), the mutation teeth, and the cross-repo vocabulary
   coherence pin.

   Regression anchor: a decision memory whose :content quoted `$ref:$0...`
   compiled into a self-dependency and the whole batch was rejected
   (kanban 20260713114939-47140c2a)."
  (:require [clojure.set :as set]
            [clojure.test :refer [deftest is testing]]
            [malli.generator :as mg]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-knowledge.agent.multi-batch :as mb]
            [hive-knowledge.dsl.param-domain :as pd]
            [hive-knowledge.dsl.verbs :as dv]))

;; ============================================================================
;; Schema-synthesized — generated from the malli schemas
;; ============================================================================

;; THE ROLE-TOTALITY THEOREM: param-role is total over keywords, lands in the
;; closed enum, and vocabulary-set membership IS the role.
;; :mutation false — the corruption engine derives mutants from map ENTRIES and
;; :keyword is scalar; the teeth are supplied by hand below.
(hst/deftrifecta-from-schema role-totality
  hive-knowledge.dsl.param-domain/param-role
  {:in        :keyword
   :out       pd/ParamRole
   :rel       (fn [k role]
                (case role
                  :param/meta        (contains? pd/meta-param-keys k)
                  :param/prose       (contains? pd/prose-param-keys k)
                  :param/addressable (and (not (contains? pd/meta-param-keys k))
                                          (not (contains? pd/prose-param-keys k)))))
   :mutation  false
   :num-tests 300})

(deftest vocabulary-is-a-partition
  (testing "meta and prose never overlap — role assignment is unambiguous"
    (is (empty? (set/intersection pd/meta-param-keys pd/prose-param-keys))))
  (testing "every generated ProseParamKey has role :param/prose"
    (doseq [k (mg/sample pd/ProseParamKey {:size 30})]
      (is (= :param/prose (pd/param-role k)))))
  (testing "every generated MetaParamKey has role :param/meta"
    (doseq [k (mg/sample pd/MetaParamKey {:size 30})]
      (is (= :param/meta (pd/param-role k))))))

;; ============================================================================
;; THE QUOTATION THEOREM — prose params are invariant across both strata
;; ============================================================================

(def ^:private ref-laden
  "Prose that quotes every ref shape the DSL knows — including a
   self-reference, the exact crystallization incident."
  "compiled to $ref:$0.data.id — never write bare $0 or $ref:$1.id in :from")

(deftest quotation-theorem-substitution
  (testing "resolve-op-refs is IDENTITY on every prose param, for any results map"
    (doseq [k       pd/prose-param-keys
            results [{} {"$0" {:id "$0" :data {:id "real-id"}}}]]
      (let [op {:id "$1" :tool "memory" :command "add" k ref-laden}]
        (is (= ref-laden (get (mb/resolve-op-refs op results) k))
            (str k " must survive execution verbatim")))))
  (testing "property: any generated string with an injected ref survives in prose"
    (doseq [s (mg/sample :string {:size 100})]
      (let [v  (str s " $ref:$0.data.id " s)
            op {:id "$1" :tool "kanban" :command "create" :description v}]
        (is (= v (:description (mb/resolve-op-refs op {"$0" {:data {:id "x"}}}))))))))

(deftest quotation-theorem-collection
  (testing "refs quoted in prose contribute NO dependency at the executor"
    (doseq [k pd/prose-param-keys]
      (is (= #{} (mb/collect-ref-op-ids
                  {:id "$0" :tool "memory" :command "add" k ref-laden})))))
  (testing "refs in addressable params ARE still collected — no over-scoping"
    (is (= #{"$0"} (mb/collect-ref-op-ids
                    {:id "$1" :tool "kg" :command "edge"
                     :from "$ref:$0.data.id" :to "node-2"
                     :description ref-laden})))))

(deftest addressable-params-still-resolve
  (testing "a ref in :from substitutes while :content quotes — side by side"
    (let [op       {:id "$2" :tool "kg" :command "edge"
                    :from "$ref:$0.data.id" :to "node-2" :content ref-laden}
          resolved (mb/resolve-op-refs op {"$0" {:id "$0" :data {:id "real-id"}}})]
      (is (= "real-id" (:from resolved)))
      (is (= "node-2" (:to resolved)))
      (is (= ref-laden (:content resolved))))))

;; ============================================================================
;; Contract — the compile stratum through an injected parser (DIP)
;; ============================================================================

(defn- stub-parser
  "ISentenceParser double: params pass through, verb recorded."
  []
  (reify dv/ISentenceParser
    (-parse [_ sentences]
      (mapv (fn [[verb params]] (assoc params :verb verb)) sentences))))

(deftest compile-quotes-prose-and-wires-addressable
  (testing "the crystallization regression: ref-laden :content wires no deps"
    (let [[add] (dv/compile-verbs [["m+" {:content ref-laden}]] (stub-parser))]
      (is (nil? (:error add)))
      (is (nil? (:depends_on add)) "quoted refs are not dependencies — no self-dep")
      (is (= ref-laden (:content add)) "prose reaches the op verbatim")))
  (testing "an addressable bare-op ref still wires its dependency"
    (let [[_ edge] (dv/compile-verbs [["m+" {:content ref-laden}]
                                      ["k>" {:from "$0" :to "node-2"
                                             :description ref-laden}]]
                                     (stub-parser))]
      (is (nil? (:error edge)))
      (is (= ["$0"] (:depends_on edge)) "only the :from ref wires; prose is quotation")
      (is (= ref-laden (:description edge))))))

;; ============================================================================
;; Mutation teeth — would the theorems CATCH a broken role table?
;; ============================================================================

(mut/deftest-mutations role-mutants-are-caught
  hive-knowledge.dsl.param-domain/param-role
  [["prose treated as addressable — the incident class"
    (fn [k] (if (contains? pd/meta-param-keys k) :param/meta :param/addressable))]
   ["everything non-meta treated as prose — refs stop resolving entirely"
    (fn [k] (if (contains? pd/meta-param-keys k) :param/meta :param/prose))]]
  (fn []
    (testing "executor stratum: whole-string ref in prose quotes, in :from resolves"
      (let [op       {:id "$2" :tool "memory" :command "add"
                      :content "$ref:$1.data.id" :from "$ref:$0.data.id"}
            resolved (mb/resolve-op-refs op {"$0" {:data {:id "real"}}
                                             "$1" {:data {:id "self"}}})]
        (is (= "$ref:$1.data.id" (:content resolved)) "prose stays verbatim")
        (is (= "real" (:from resolved)) "addressable resolves")))
    (testing "compile stratum: embedded refs in prose wire no deps"
      (let [[add] (dv/compile-verbs [["m+" {:content ref-laden}]] (stub-parser))]
        (is (nil? (:depends_on add)) "quoted refs are not dependencies")))))

;; ============================================================================
;; Cross-repo coherence — the mirror must equal the canonical (require deferred)
;; ============================================================================

(deftest vocabulary-coheres-with-hive-mcp
  (testing "hk mirror == hive-mcp canonical vocabulary (skip when core absent)"
    (when-let [core-prose (try (require 'hive-mcp.dsl.param-domain)
                               (some-> (find-var 'hive-mcp.dsl.param-domain/prose-param-keys) deref)
                               (catch Throwable _ nil))]
      (is (= pd/prose-param-keys core-prose))
      (is (= pd/meta-param-keys
             (some-> (find-var 'hive-mcp.dsl.param-domain/meta-param-keys) deref))))))
