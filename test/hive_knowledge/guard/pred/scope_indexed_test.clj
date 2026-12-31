;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.scope-indexed-test
  "`:pred/scope-indexed` / `:pred/scope-unindexed` over a stub filesystem (a
   map of manifests) and a stub carto (a map scope -> indexed?), then the
   proposed Grep/Glob rule pair through the addon's decide."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.examples :as gx]
            [hive-guard.core.match :as gm]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.memory-source :as ms]
            [hive-knowledge.guard.pred.scope-indexed :as si]))

;;; --- stubs -------------------------------------------------------------------

(def ^:private manifests
  {"/w/ws"      {:project-id "ws"}
   "/w/ws/a"    {:project-id "a" :parent "ws"}
   "/w/cold"    {:project-id "cold"}
   "/w/unknown" {:project-id "unknown"}})

(def ^:private stub-fx
  {:manifest-at manifests
   :checkout-of (fn [d] (if (= "/w/wt/a-fix" d) "/w/ws/a" d))
   :indexed?    {"ws" true "a" true "cold" false}
   :home        "/h/u"})

(defn- ev
  ([tool input] (ev "/w/ws/a" tool input))
  ([cwd tool input]
   {:guard/phase :pre-tool :guard/harness :claude-code :cwd cwd
    :tool/name tool :tool/input input}))

(defn- state [event] (si/indexed-state event {} stub-fx))

;;; --- the pure judgement --------------------------------------------------------

(deftest an-unnarrowed-or-source-narrowed-search-of-an-indexed-tree-is-indexed
  (is (= :indexed (state (ev "Grep" {:pattern "defn"}))))
  (is (= :indexed (state (ev "Grep" {:pattern "defn" :path "src"}))))
  (is (= :indexed (state (ev "Grep" {:pattern "defn" :glob "*.clj"}))))
  (is (= :indexed (state (ev "Grep" {:pattern "defn" :type "clojure"}))))
  (is (= :indexed (state (ev "Glob" {:pattern "**/*.cljc"}))))
  (is (= :indexed (state (ev "Glob" {:pattern "src/**/*.rs" :path "/w/ws"})))))

(deftest a-search-narrowed-to-non-source-is-neither
  (is (nil? (state (ev "Grep" {:pattern "defn" :glob "*.md"}))))
  (is (nil? (state (ev "Grep" {:pattern "defn" :type "yaml"}))))
  (is (nil? (state (ev "Glob" {:pattern "**/*.edn"})))))

(deftest an-unindexed-tree-is-unindexed
  (is (= :unindexed (state (ev "Grep" {:pattern "defn" :path "/w/cold/src"}))))
  (is (= :unindexed (state (ev "/w/cold" "Glob" {:pattern "**/*.clj"})))))

(deftest carto-that-cannot-say-matches-nothing
  (testing "the scope has no answer from carto"
    (is (nil? (state (ev "Grep" {:pattern "x" :path "/w/unknown"})))))
  (testing "no manifest above the root"
    (is (nil? (state (ev "/tmp" "Grep" {:pattern "x"})))))
  (testing "no cwd and a relative path"
    (is (nil? (state {:tool/name "Grep" :tool/input {:pattern "x" :path "src"}}))))
  (testing "a probe that throws"
    (is (nil? (si/indexed-state (ev "Grep" {:pattern "x"}) {}
                                (assoc stub-fx :indexed? (fn [_] (throw (ex-info "down" {})))))))))

(deftest a-linked-worktree-is-judged-as-its-main-checkout
  (is (= :indexed (state (ev "/w/wt/a-fix" "Grep" {:pattern "defn"})))))

(deftest a-rule-can-widen-the-source-regex
  (is (= :indexed (si/indexed-state (ev "Grep" {:pattern "x" :glob "*.py"})
                                    {:match/source-re "\\.py$"} stub-fx))))

;;; --- the rule pair through decide ------------------------------------------------

(def ^:private entry-id "20260529133309-1805d6d4")

(defn- rules []
  (ms/parse-rules
   {:id      entry-id
    :content (str "```guard-rule\n"
                  (slurp (io/resource "hive_knowledge/guard/scope_indexed_rules.edn"))
                  "\n```")}))

(use-fixtures :each
  il/isolated-ledger
  (fn [f]
    (try
      (doseq [[k p] (si/make-preds (constantly stub-fx))] (gm/register-pred! k p))
      (f)
      (finally (si/register-preds!)))))

(defn- with-addon [f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test (rules))]
                            :mode :enforce :ledger-path false})
      (f)
      (finally (proto/shutdown! a)))))

(deftest the-block-parses-and-holds-its-examples
  (let [rs (rules)
        report (gx/audit rs)]
    (is (= 2 (count rs)))
    (is (= [] (:failed report)) (pr-str (:results report)))
    (is (every? #(= [entry-id] (:rule/citations %)) rs))))

(deftest grep-and-glob-deny-where-carto-can-answer-and-warn-where-it-cannot
  (with-addon
    (fn []
      (let [d (ga/decide :mcp {:tool "Grep" :input {:pattern "defn" :path "/w/ws/a/src"}
                               :cwd "/w/ws/a"})]
        (is (= :deny (:guard/verdict d)))
        (is (= :guard/carto-first-no-harness-search-of-indexed-tree (:guard/rule-id d))))
      (let [d (ga/decide :mcp {:tool "Glob" :input {:pattern "**/*.clj"} :cwd "/w/ws/a"})]
        (is (= :deny (:guard/verdict d))))
      (let [d (ga/decide :mcp {:tool "Grep" :input {:pattern "defn" :path "/w/cold/src"}
                               :cwd "/w/ws/a"})]
        (is (= :warn (:guard/verdict d)))
        (is (= :guard/carto-first-harness-search-of-unindexed-tree (:guard/rule-id d))))
      (let [d (ga/decide :mcp {:tool "Grep" :input {:pattern "defn" :glob "*.md"}
                               :cwd "/w/ws/a"})]
        (is (not (#{:deny :warn} (:guard/verdict d))))))))
