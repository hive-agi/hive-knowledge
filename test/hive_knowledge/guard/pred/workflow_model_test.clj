;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.workflow-model-test
  "The Workflow model guard, pinned (card 20261111122155-0927c50f).

   `workflow_model_rules.edn` beside this file is a verbatim copy of the fenced
   guard-rule block of memory entry 20261111122128-05cb3427: the textual rule
   that was there, plus the predicate rule that closes the inheritance gap.
   The rules are parsed through the same path the memory source uses and
   judged through `match/matches?`, with the predicate registered through its
   own port and the scriptPath file read through `*read-script*`."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.examples :as examples]
            [hive-guard.core.match :as match]
            [hive-knowledge.guard.memory-source :as memory-source]
            [hive-knowledge.guard.pred.workflow-model :as wm]))

(wm/register-preds!)

(def ^:private rules
  (memory-source/parse-rules
   {:id       "20261111122128-05cb3427"
    :type     "convention"
    :tags     ["guard-rule"]
    :duration "permanent"
    :content  (str "# workflow model\n\n```guard-rule\n"
                   (slurp (io/resource "hive_knowledge/guard/pred/workflow_model_rules.edn"))
                   "\n```\n")}))

(defn- fired
  "Ids of the rules that match a Workflow call with `input`."
  [input]
  (let [event {:guard/phase :pre-tool :guard/harness :claude-code
               :tool/name "Workflow" :tool/input input}]
    (set (keep #(when (match/matches? % event) (:rule/id %)) rules))))

(def ^:private meta-line
  "export const meta = { name: 'p', description: 'd', phases: [{ title: 'A' }] }\n")

(defn- script [& body] (apply str meta-line body))

(deftest the-block-parses-into-two-valid-rules
  (is (= [:guard/workflow-no-top-tier-model :guard/workflow-agent-model-explicit]
         (mapv :rule/id rules)))
  (is (every? match/evaluable? rules))
  (is (every? examples/examples-hold? rules)))

(deftest an-explicit-top-tier-model-is-refused
  (let [hit (fired {:script (script "await agent('do x', { label: 'a', model: 'fable' })")})]
    (is (contains? hit :guard/workflow-no-top-tier-model) "the textual rule fires")
    (is (contains? hit :guard/workflow-agent-model-explicit) "and the predicate does too"))
  (is (seq (fired {:script (script "await agent(`x`, { model: \"claude-mythos-1\" })")}))))

(deftest an-agent-with-no-model-inherits-and-is-refused
  (testing "the inheritance gap: the textual rule is silent, the predicate is not"
    (is (= #{:guard/workflow-agent-model-explicit}
           (fired {:script (script "const r = await agent('do x', { label: 'a', phase: 'A' })")}))))
  (is (= #{:guard/workflow-agent-model-explicit}
         (fired {:script (script "const r = await agent('do x')")})))
  (testing "one bare call among explicit ones is enough"
    (is (= #{:guard/workflow-agent-model-explicit}
           (fired {:script (script "await agent('a', { model: 'sonnet' })\n"
                                   "await parallel(XS.map(x => () => agent(`${x}`, { label: x })))")})))))

(deftest every-agent-on-an-allowed-model-passes
  (is (empty? (fired {:script (script "const M = 'haiku'\n"
                                      "await agent('a', { label: 'a', model: 'sonnet', schema: S })\n"
                                      "await pipeline(XS, x => agent(`${x} ${y}`, { model: M }),\n"
                                      "  (r, x) => agent('review', { model: 'claude-sonnet-4-6' }))")})))
  (testing "a prompt that only MENTIONS a top-tier model is not refused"
    (is (empty? (fired {:script (script "await agent('compare fable and mythos pricing', { model: 'haiku' })\n"
                                        "// agent('commented out')\n"
                                        "log('agent(x) is not a call here')")}))))
  (testing "the predicate reads the opts, not text inside the prompt"
    (is (= [] (wm/violations ["haiku"] "agent(`run {model: 'fable'}`, { model: 'haiku' })")))))

(deftest a-model-the-guard-cannot-resolve-is-refused
  (is (= [:unresolved] (mapv :problem (wm/violations ["sonnet"] "agent('a', opts)"))))
  (is (= [:unresolved] (mapv :problem (wm/violations ["sonnet"] "agent('a', { ...base })"))))
  (is (= [:unresolved] (mapv :problem (wm/violations ["sonnet"] "agent('a', { model: pick(x) })"))))
  (is (= [] (wm/violations ["sonnet"] "agent('a', { ...base, model: 'sonnet' })"))))

(deftest the-allowed-set-is-rule-data
  (let [input {:tool/input {:script "agent('a', { model: 'opus' })"}}]
    (is (false? (wm/pred-workflow-agent-model-not-allowed input {})) "opus is allowed by default")
    (is (true? (wm/pred-workflow-agent-model-not-allowed
                input {:match/allowed-models ["sonnet" "haiku"]})))))

(deftest a-saved-script-is-judged-through-the-read-port
  (let [files {"/s/wf.js" (script "await agent('x', { label: 'a' })")
               "/s/ok.js" (script "await agent('x', { model: 'haiku' })")}]
    (binding [wm/*read-script* files]
      (is (= #{:guard/workflow-agent-model-explicit} (fired {:scriptPath "/s/wf.js"})))
      (testing "scriptPath takes precedence over script"
        (is (empty? (fired {:scriptPath "/s/ok.js" :script "agent('x')"}))))
      (testing "an unreadable scriptPath falls back to the script"
        (is (seq (fired {:scriptPath "/s/missing.js" :script "agent('x')"})))))))

(deftest a-call-by-name-alone-is-not-judged
  (is (empty? (fired {:name "deep-research" :args {:q "x"}}))))

(deftest only-the-workflow-tool-is-judged
  (let [event {:guard/phase :pre-tool :tool/name "Agent"
               :tool/input {:prompt "x" :script "agent('x')"}}]
    (is (not-any? #(match/matches? % event) rules))))

(deftest registering-is-a-registration-not-an-edit
  (wm/register-preds!)
  (is (contains? (match/registered-preds) :pred/workflow-agent-model-not-allowed)))
