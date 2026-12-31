;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.late-binding-test
  "The host predicates are registered LATE-BOUND: the registry holds each pred's
   VAR, so a hot reload of a pred namespace (which rebinds the var) reaches the
   guard without a second `register-preds!`. Mirrors hive-guard's
   late_binding_test (card 20261214135850-2382ce5e)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.agent-scope :as agent-scope]
            [hive-knowledge.guard.branch-lifecycle :as branch-lifecycle]
            [hive-knowledge.guard.build-output :as build-output]
            [hive-knowledge.guard.host-preds :as host-preds]
            [hive-knowledge.guard.idle-on-human :as idle]
            [hive-knowledge.guard.pred.broad-kill :as broad-kill]
            [hive-knowledge.guard.pred.cold-test :as cold-test]
            [hive-knowledge.guard.pred.eval-write :as eval-write]
            [hive-knowledge.guard.pred.plan :as plan]
            [hive-knowledge.guard.pred.project-scope :as project-scope]
            [hive-knowledge.guard.pred.scope-indexed :as scope-indexed]
            [hive-knowledge.guard.pred.session-tools :as session-tools]
            [hive-knowledge.guard.pred.shell-search :as shell-search]
            [hive-knowledge.guard.pred.test-jvm :as test-jvm]
            [hive-knowledge.guard.pred.umbrella-worktree :as umbrella]
            [hive-knowledge.guard.pred.workflow-model :as workflow-model]
            [hive-knowledge.guard.question-at-stop :as question-at-stop]))

(def ^:private markdown-plan
  "# P\n\n## step-1: a\nDepends on: none.\n")

(defn- rule-for [k]
  {:rule/id :t/late :rule/phases #{:pre-tool}
   :rule/match {:match/pred k}
   :rule/verdict :deny :rule/reason "r"})

(def ^:private event
  {:guard/phase :pre-tool :tool/name "mcp__hive__memory"
   :tool/input {:command "add" :type "plan" :content markdown-plan}})

(defn- refuses? []
  (binding [plan/*edn-plan?* plan/textual-edn-plan?]
    (gm/matches? (rule-for :pred/plan-memory-not-edn) event)))

(deftest a-registered-hive-knowledge-pred-follows-a-redefinition
  (let [orig @#'plan/pred-plan-memory-not-edn]
    (try
      (plan/register-preds!)
      (is (true? (refuses?)) "the real pred refuses a markdown plan")
      (alter-var-root #'plan/pred-plan-memory-not-edn (constantly (fn [_ _] false)))
      (testing "no re-registration: the registry reaches the new fn"
        (is (false? (refuses?))))
      (finally
        (alter-var-root #'plan/pred-plan-memory-not-edn (constantly orig))
        (plan/register-preds!)))
    (is (true? (refuses?)) "the original fn is back")))

(deftest the-scope-indexed-preds-read-the-live-fx-at-call-time
  (let [orig scope-indexed/carto-fx
        ev   {:guard/phase :pre-tool :tool/name "Grep" :cwd "/w/ws/a"
              :tool/input {:pattern "defn"}}
        fx   {:manifest-at {"/w/ws/a" {:project-id "a"}}
              :checkout-of identity
              :indexed?    {"a" true}
              :home        "/h/u"}]
    (try
      (scope-indexed/register-preds!)
      (is (false? (gm/matches? (rule-for :pred/scope-indexed) ev))
          "the live fx knows no /w/ws/a")
      (alter-var-root #'scope-indexed/carto-fx (constantly (fn [] fx)))
      (is (true? (gm/matches? (rule-for :pred/scope-indexed) ev))
          "a rebound carto-fx is read by the registered var")
      (is (false? (gm/matches? (rule-for :pred/scope-unindexed) ev)))
      (finally
        (alter-var-root #'scope-indexed/carto-fx (constantly orig))
        (scope-indexed/register-preds!)))))

(deftest every-shipped-registration-holds-a-var
  (let [registrars [plan/register-preds! project-scope/register-preds!
                    host-preds/register-preds! scope-indexed/register-preds!
                    cold-test/register-preds! test-jvm/register-preds!
                    broad-kill/register-preds! build-output/register-preds!
                    branch-lifecycle/register-preds! agent-scope/register-preds!
                    session-tools/register-preds! workflow-model/register-preds!
                    umbrella/register-preds! eval-write/register-preds!
                    shell-search/register-preds!]
        shipped [:pred/outside-session-projects :pred/plan-memory-not-edn
                 :pred/argv-by-agent :pred/ai-attribution
                 :pred/ai-attribution-pattern :pred/argv-match-scripts
                 :pred/git-identity-pattern
                 :pred/unfinished-branches :pred/creates-branch
                 :pred/shell-code-search :pred/carto-unavailable
                 :pred/shell-pipe-filter-only :pred/shell-git-history
                 :pred/carto-history-loaded :pred/shell-listing-grep
                 :pred/cold-test-launch :pred/stale-build-output
                 :pred/build-output-unknown :pred/uncapped-test-jvm
                 :pred/broad-process-kill :pred/eval-writes-path
                 :pred/workflow-agent-model-not-allowed
                 :pred/session-hive-tools-lost
                 :pred/worktree-on-multi-project-root
                 :pred/by-agent :pred/by-worker-agent
                 :pred/git-switch-in-main-checkout
                 :pred/scope-indexed :pred/scope-unindexed]]
    (doseq [f registrars] (f))
    (let [held @@#'gm/preds]
      (doseq [k shipped]
        (is (var? (get held k)) (str k " is registered as a bare fn value"))))))

(deftest install-registers-the-var-for-the-two-stop-preds
  (let [preds (atom {})
        resolve {'hive-guard.core.match/register-pred! #(swap! preds assoc %1 %2)
                 'hive-knowledge.guard.addon/register-enricher! (fn [& _] nil)}]
    (question-at-stop/install! resolve (constantly nil))
    (idle/install! resolve (constantly nil))
    (is (var? (get @preds question-at-stop/pred-key)))
    (is (var? (get @preds idle/pred-key)))))
