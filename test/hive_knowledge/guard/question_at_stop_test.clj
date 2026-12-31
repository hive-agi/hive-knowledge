;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.question-at-stop-test
  "`:guard/question-at-stop-use-ask` through its port: the ending turn is a
   stub `ITurnSource`, the predicate is registered with the real engine, and
   the rule is judged by `engine/evaluate-all`. No with-redefs.
   Acceptance (card 20261122162337-6fd3761d) is tagged A1..A5 below."
  (:require [cheshire.core :as json]
            [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-knowledge.guard.question-at-stop :as q]
            [hive-spi.guard.ports :as gp]
            [hive-spi.guard.rule :as gr]))

(use-fixtures :each
  (fn [t]
    (gm/register-pred! q/pred-key q/pred-question-without-ask)
    (q/reset-shadow-hits!)
    (try (t) (finally (q/reset-shadow-hits!)))))

;;; --- helpers ----------------------------------------------------------------

(def land-or-wait "Branch is green and reviewed.\n\nShould I land it or wait?")

(def hivemind-ask
  {:name "mcp__hive__swarm"
   :input {:command "hivemind ask" :question "Land feat/x?" :options ["land" "wait"]}})

(defn- stop [] {:guard/phase :stop :guard/harness :claude-code :session/id "s1"})

(def enforcing-rule (gr/guard-rule (assoc-in q/rule [:rule/match :match/shadow?] false)))
(def shadow-rule (gr/guard-rule q/rule))

(defn- judge
  "The decision `rule` reaches at Stop for `turn`, read through a stub source."
  ([turn] (judge enforcing-rule turn))
  ([rule turn]
   (engine/evaluate-all [rule] ((q/enricher (q/static-turn-source turn)) (stop)))))

(defn- warns? [d] (= :warn (:guard/verdict d)))

;;; --- acceptance --------------------------------------------------------------

(deftest a1-a-closing-question-with-no-ask-warns-with-the-reminder
  (let [d (judge {:final-text land-or-wait :tool-calls []})]
    (is (warns? d))
    (is (= :guard/question-at-stop-use-ask (:guard/rule-id d)))
    (is (str/includes? (:guard/reason d) "hivemind ask"))
    (is (str/includes? (:guard/reason d) "park"))
    (is (str/includes? (:guard/reason d) "Should I land it or wait?")
        "the detail names the question it found")))

(deftest a2-the-same-text-with-a-hivemind-ask-passes
  (is (not (warns? (judge {:final-text land-or-wait :tool-calls [hivemind-ask]}))))
  (testing "every ask spelling counts"
    (doseq [call [{:name "AskUserQuestion" :input {:questions []}}
                  {:name "mcp__hive__swarm" :input {:command "ss ask" :to "parent"}}
                  {:name "mcp__hive__swarm" :input {:command "ask" :question "x"}}
                  {:name "mcp__hive__multi" :input {:tool "hivemind" :command "ask"}}
                  {:name "swarm" :input {:command "hivemind ask"}}
                  ;; a bb-ling hands the wire's JSON arguments unparsed
                  {:name "swarm" :input {:raw "{\"command\":\"hivemind ask\",\"question\":\"x\"}"}}]]
      (is (not (warns? (judge {:final-text land-or-wait :tool-calls [call]}))) (pr-str call)))))

(deftest a3-a-question-only-inside-fenced-code-passes
  (doseq [text ["Done. The probe:\n\n```clojure\n;; should I land it?\n(land?)\n```"
                "Done.\n\n~~~\nDo you want this?\n~~~"
                "Quoted from the brief:\n\n> Should I land it or wait?\n\nAll landed."
                "The flag is `ok?` and the run passed."]]
    (is (not (warns? (judge {:final-text text}))) text)))

(deftest a4-a-needs-input-line-with-no-ask-warns
  (is (warns? (judge {:final-text "Tests green.\n\nneeds input: which repo gets the port\n\nPausing here."})))
  (is (warns? (judge {:final-text "- **Needs input:** the model for reviewers."}))))

(deftest a5-shadow-mode-counts-and-stays-silent
  (testing "the rule ships in shadow mode"
    (is (true? (get-in q/rule [:rule/match :match/shadow?]))))
  (let [d (judge shadow-rule {:final-text land-or-wait})]
    (is (not (warns? d)) "a shadowed match shows nothing")
    (is (= 1 (:count (q/shadow-hits))))
    (is (= "Should I land it or wait?" (get-in (q/shadow-hits) [:last :question]))))
  (testing ":match/shadow? false is the switch to :warn"
    (is (warns? (judge enforcing-rule {:final-text land-or-wait})))))

;;; --- detector branches ---------------------------------------------------------

(deftest addressed-and-closing-questions-are-found
  (doseq [[text want] [["Do you want me to rebase first?" "Do you want me to rebase first?"]
                       ["Alice, should I delete the branch? Also the docs moved." "Alice, should I delete the branch?"]
                       ["Two ways: A or B.\n\nWhich option do you prefer?" "Which option do you prefer?"]
                       ["Ready to ship.\n\nLet me know if I should push." "Let me know if I should push."]
                       ["All set. Ok to merge?" "Ok to merge?"]]]
    (is (= want (q/question-in text)) text)))

(deftest a-report-with-no-question-passes
  (doseq [text ["Landed #12 at abc123. Tests 40/40 green."
                "Why did it fail? The cache was stale. Fixed in abc123, all green."
                ""
                nil]]
    (is (nil? (q/question-in text)) (pr-str text))))

(deftest an-answer-to-a-human-question-is-not-an-ask
  (is (not (warns? (judge {:prompt "Is the build green?"
                           :final-text "Yes, green. Want the log too?"}))))
  (is (warns? (judge {:prompt "Land the PR."
                      :final-text "Conflicts in deps.edn. Should I rebase or merge?"}))))

(deftest only-stop-is-judged-and-a-reentry-is-left-alone
  (let [enrich (q/enricher (q/static-turn-source {:final-text land-or-wait}))]
    (is (= {:guard/phase :pre-tool :tool/name "Bash"}
           (enrich {:guard/phase :pre-tool :tool/name "Bash"})))
    (is (nil? (:turn/question (enrich (assoc (stop) :stop/hook-active? true)))))))

(deftest a-throwing-or-blind-source-judges-nothing
  (let [boom (reify q/ITurnSource (ending-turn [_ _] (throw (ex-info "down" {}))))]
    (is (= (stop) ((q/enricher boom) (stop)))))
  (is (= (stop) ((q/enricher (q/static-turn-source nil)) (stop)))))

;;; --- sources ---------------------------------------------------------------

(defn- jsonl [& entries] (str/join "\n" (map json/generate-string entries)))

(def transcript
  (jsonl {:type "user" :message {:role "user" :content "earlier prompt?"}}
         {:type "assistant" :message {:content [{:type "text" :text "old answer"}]}}
         {:type "user" :message {:role "user" :content [{:type "text" :text "Land the PR."}]}}
         {:type "assistant" :message {:content [{:type "tool_use" :name "Bash" :input {:command "git status"}}]}}
         {:type "user" :message {:content [{:type "tool_result" :content "clean"}]}}
         {:type "assistant" :message {:content [{:type "text" :text land-or-wait}]}}))

(deftest the-claude-transcript-yields-the-last-turn
  (let [t (q/transcript-turn transcript)]
    (is (= land-or-wait (:final-text t)))
    (is (= [{:name "Bash" :input {:command "git status"}}] (:tool-calls t)))
    (is (= "Land the PR." (:prompt t)) "a tool_result is not a human prompt"))
  (is (nil? (q/transcript-turn "not json\n{}")))
  (testing "the transcript source reads through its read seam"
    (let [read (fn [path _n] (when (= "/t.jsonl" path) transcript))
          src  (q/claude-transcript-source read)]
      (is (= land-or-wait (:final-text (q/ending-turn src (assoc (stop) :transcript/path "/t.jsonl"))))))))

(deftest a-bb-ling-turn-end-arrives-over-mcp
  (let [p  (mcp/make-projection)
        ev (gp/decode-event p {:phase :stop :agent-id "ling-1"
                               :turn {:final-text land-or-wait :tool-calls [] :prompt "do x"}})]
    (is (= :stop (:guard/phase ev)))
    (is (= land-or-wait (:final-text (q/event-turn ev))))
    (is (warns? (engine/evaluate-all [enforcing-rule]
                                     ((q/enricher (q/event-turn-source)) ev)))))
  (testing "a bare :stop is still not the MCP projection's moment"
    (is (nil? (gp/decode-event (mcp/make-projection) {:phase :stop})))))

;;; --- wiring -----------------------------------------------------------------

(deftest install-registers-through-the-resolved-engine
  (let [preds (atom {}) enrichers (atom {})
        resolve {'hive-guard.core.match/register-pred!           #(swap! preds assoc %1 %2)
                 'hive-knowledge.guard.addon/register-enricher!   #(swap! enrichers assoc %1 %2)
                 'hive-guard.core.match/unregister-pred!          #(swap! preds dissoc %)
                 'hive-knowledge.guard.addon/unregister-enricher! #(swap! enrichers dissoc %)}]
    (is (= {:pred? true :enricher? true}
           (q/install! resolve (q/static-turn-source {:final-text land-or-wait}))))
    (let [e ((get @enrichers q/enricher-key) (stop))]
      (is ((get @preds q/pred-key) e {:match/shadow? false})))
    (q/uninstall! resolve)
    (is (empty? @preds))
    (is (empty? @enrichers)))
  (is (= {:pred? false :enricher? false}
         (q/install! (constantly nil) (q/static-turn-source nil)))))

(deftest the-guard-rule-block-reads-back-as-the-rule
  (let [block (q/guard-rule-block)
        edn   (second (re-find #"(?s)```guard-rule\s*\n(.*?)```" block))]
    (is (= q/rule (edn/read-string edn)))
    (is (gr/guard-rule (edn/read-string edn)) "a valid GuardRule")))
