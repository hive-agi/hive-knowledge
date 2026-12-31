;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.idle-on-human-test
  "`:guard/coordinator-idle-on-human` through its port: the ending turn is a
   stub `ITurnSource`, the predicate is registered with the real engine, and
   the rule is judged by `engine/evaluate-all`. No with-redefs.

   The table is the design's (20261127183850-50fc5bca, section 6): 7 `:fires`
   and 7 `:passes`. The two acceptance cases from the card
   (20261127182538-66ca2ea2) are tagged A1 / A2."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-guard.core.engine :as engine]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.idle-on-human :as idle]
            [hive-knowledge.init]
            [hive-knowledge.guard.question-at-stop :as q]
            [hive-spi.guard.rule :as gr]))

(use-fixtures :each
  (fn [t]
    (gm/register-pred! idle/pred-key idle/pred-idle-on-human)
    (idle/reset-shadow-hits!)
    (try (t) (finally (idle/reset-shadow-hits!)))))

;;; --- helpers ----------------------------------------------------------------

(defn- stop
  "A coordinator's Stop. `:agent/kind` is what `:rule/agent-kinds` reads once
   hive-spi #46 is on the classpath; `coordinator-caller?` reads the id
   either way."
  []
  {:guard/phase :stop
   :guard/harness :claude-code
   :session/id "746a0eed-7c1e-4d2a-9b0e-000000000001"
   :agent/id "coordinator:746a0eed"
   :agent/kind :coordinator})

(defn- ling-stop
  "A headless ling's Stop: the harness stamps the ling mark, so it is not a
   coordinator's turn."
  []
  {:guard/phase :stop
   :guard/harness :claude-code
   :session/id "ling-3-session"
   :agent/id "ling-3"
   :agent/kind :ling
   :ling/depth 1})

(def shadow-rule (gr/guard-rule idle/rule))
(def enforcing-rule (gr/guard-rule (assoc-in idle/rule [:rule/match :match/shadow?] false)))

(defn- judge
  "The decision `rule` reaches at Stop for `turn`, read through a stub source."
  ([turn] (judge enforcing-rule (stop) turn))
  ([rule turn]
   (engine/evaluate-all [rule] ((idle/enricher (q/static-turn-source turn)) (stop))))
  ([rule event turn]
   (engine/evaluate-all [rule] ((idle/enricher (q/static-turn-source turn)) event))))

(defn- idle? [d] (= :warn (:guard/verdict d)))

(def hivemind-ask
  {:name "mcp__hive__swarm"
   :input {:command "hivemind ask" :question "Land #57-#60?"
           :options ["land" "wait"] :expects "choice"}})

;;; --- acceptance (the card's two cases) ---------------------------------------

(def a1-turn-end
  "The real 2026-11-27 turn end of %3 (coordinator:0f380d2a), pasted into the
   convention (20261127182530-7a9a9276) and into the design."
  (str "Landed #57, #58 and #59 on staging; each is one commit and CI is green "
       "on all four lanes.\n\n"
       "needs input: Alice, autonomous #57, #58, #59 and #60 are all green and "
       "mergeable; this session can't merge on a relayed go, so type \"merge "
       "#57-#60\" here and I will land them."))

(deftest a1-a-lane-that-needs-input-fires
  (let [d (judge {:final-text a1-turn-end :tool-calls [] :prompt "keep going"})]
    (is (idle? d) "the lane's own turn end must fire")
    (is (= :guard/coordinator-idle-on-human (:guard/rule-id d)))
    (is (str/includes? (:guard/reason d) "hivemind ask"))
    (is (str/includes? (:guard/reason d) "needs input: Alice")
        "the detail names the line it found")))

(deftest a2-a-turn-that-asked-then-wrote-needs-input-passes
  (is (not (idle? (judge {:final-text "needs input: (ask 7c1e4) merge #57-#60 pending Alice's go"
                          :tool-calls [hivemind-ask]
                          :prompt "land what you can"})))
      "the ask WAS raised; the status line may still be written (convention point 3)")
  (testing "every ask spelling counts"
    (doseq [call [{:name "AskUserQuestion" :input {:questions []}}
                  {:name "mcp__hive__swarm" :input {:command "ss ask" :to "parent"}}
                  {:name "mcp__hive__swarm" :input {:command "ask" :question "x"}}
                  {:name "mcp__hive__multi" :input {:tool "hivemind" :command "ask"}}
                  {:name "swarm" :input {:command "hivemind ask"}}
                  ;; a headless loop hands the wire's JSON arguments unparsed
                  {:name "swarm" :input {:raw "{\"command\":\"hivemind ask\",\"question\":\"x\"}"}}]]
      (is (not (idle? (judge {:final-text "needs input: Alice, merge?" :tool-calls [call]})))
          (pr-str call)))))

;;; --- the design's 7 :fires ---------------------------------------------------

(deftest seven-fires
  (doseq [[label text] [["acceptance: %3's needs-input line"       a1-turn-end]
                        ["a bare needs-input line"                 "All four lanes green and mergeable.\n\nneeds input: Alice"]
                        ["waiting on you"                          "Waiting on you: which branch should I land first?"]
                        ["your call, in the closing paragraph"     "Your call: rebase onto staging or merge main?"]
                        ["a closing question addressed by name"     "Alice, merge #57-#60?"]
                        ["a blocker that needs a decision"          "Blocker: the secret is not in the vault.\n\nneeds input: Alice, which key should I use"]
                        ["an offered decision"                      "Two options. Should I land it now or wait for CI?"]]]
    (testing label
      (is (idle? (judge {:final-text text :tool-calls []})) text))))

;;; --- the design's 7 :passes --------------------------------------------------

(deftest seven-passes
  (testing "1. a ling asking its PARENT is out of scope"
    (is (not (idle? (judge enforcing-rule (ling-stop)
                      {:final-text "needs input: parent, which port do you want?" :tool-calls []})))
        "coordinator-caller? is false for a ling-marked event")
    (is (not (idle? (judge enforcing-rule (assoc (ling-stop) :agent/kind :ling)
                      {:final-text "needs input: parent, which port?" :tool-calls []})))))
  (testing "2. a final report with result:"
    (is (not (idle? (judge {:final-text "Done. result: 4 lanes merged, 312 tests green, nothing pending."
                            :tool-calls []})))))
  (testing "3. hivemind ask plus a needs-input line"
    (is (not (idle? (judge {:final-text "needs input: (ask 7c1e4) merge #57-#60 pending Alice's go"
                            :tool-calls [hivemind-ask]})))))
  (testing "4. a coordinator reporting without asking"
    (is (not (idle? (judge {:final-text (str "Landed #57 and #58 at abc123. #59 is red on CI; "
                                             "I am re-running it. Next wave: #61-#63 planned.")
                            :tool-calls []})))))
  (testing "5. the ask-shaped line sits inside fenced code"
    (is (not (idle? (judge {:final-text "Done, index rebuilt.\n\n```clojure\n;; needs input: Alice\n(rebuild!)\n```"
                            :tool-calls []})))
        "strip-quoted removes the block")
    (is (not (idle? (judge {:final-text "Quoted from the convention:\n\n> needs input: Alice\n\nLanded."
                            :tool-calls []})))
        "and the blockquote")
    (is (not (idle? (judge {:final-text "The phrase is `needs input: Alice` and it is banned."
                            :tool-calls []})))
        "and inline code"))
  (testing "6. the human's prompt asked, so the text answers"
    (is (not (idle? (judge {:prompt "Is the build green?"
                            :final-text "Yes, green. Want the log too?"})))))
  (testing "7. a park on an ask"
    (is (not (idle? (judge {:final-text "Parked on ask 7c1e4, continuing the #61 review meanwhile."
                            :tool-calls [{:name "mcp__hive__swarm" :input {:command "await create"}}
                                         hivemind-ask]}))))))

;;; --- the detector ------------------------------------------------------------

(deftest the-detector-names-what-it-found
  (doseq [[text want] [["Tests green.\n\nneeds input: which repo gets the port"
                        "needs input: which repo gets the port"]
                       ["All green. type \"merge #57-#60\" here"
                        "type \"merge #57-#60\" here"]
                       ["Waiting on you: land first?"
                        "Waiting on you"]
                       ["Ready.\n\nYour call: rebase or merge?"
                        "Your call:"]
                       ["Alice, merge #57-#60?"
                        "Alice, merge #57-#60?"]
                       ["Two options. Should I land it now or wait for CI?"
                        "Should I land it now or wait for CI?"]]]
    (is (= want (idle/human-ask-in text)) text)))

(deftest the-detector-ignores-what-is-not-directed-at-the-human
  (doseq [text ["Done. result: 4 lanes merged, 312 tests green, nothing pending."
                "Landed #57 and #58 at abc123. #59 is red on CI; I am re-running it."
                "your call was right, the rebase was the cheap one"
                "waiting for your CI to finish, then I land it"
                "The gate is `ok?` and the run passed."
                ""
                nil]]
    (is (nil? (idle/human-ask-in text)) (pr-str text)))
  (testing "a mid-sentence mention of the phrase is not a directive"
    (is (nil? (idle/human-ask-in "Lanes never end on a needs input: line.")))
    (is (some? (idle/human-ask-in "Lanes never end on a directive.\n\n- **Needs input:** the model for reviewers."))
        "a bulleted, bolded line still counts"))) 

;;; --- the shadow switch, the re-entry, the sources ----------------------------

(deftest shadow-mode-counts-and-stays-silent
  (testing "the rule ships in shadow mode, at :warn"
    (is (true? (get-in idle/rule [:rule/match :match/shadow?])))
    (is (= :warn (:rule/verdict idle/rule)))
    (is (not= :deny (:rule/verdict idle/rule)) "do not arm the deny"))
  (let [d (judge shadow-rule {:final-text a1-turn-end :tool-calls []})]
    (is (not (idle? d)) "a shadowed match shows nothing")
    (is (= 1 (:count (idle/shadow-hits))))
    (is (str/includes? (get-in (idle/shadow-hits) [:last :question]) "needs input: Alice"))
    (is (= "coordinator:746a0eed" (get-in (idle/shadow-hits) [:last :agent]))))
  (testing ":match/shadow? false is the switch to :warn"
    (is (idle? (judge enforcing-rule {:final-text a1-turn-end :tool-calls []})))))

(deftest only-stop-is-judged-and-a-reentry-is-left-alone
  (let [enrich (idle/enricher (q/static-turn-source {:final-text a1-turn-end}))]
    (is (= {:guard/phase :pre-tool :tool/name "Bash"}
           (enrich {:guard/phase :pre-tool :tool/name "Bash"}))
        "every other phase is returned untouched")
    (is (nil? (:turn/idle-on-human (enrich (assoc (stop) :stop/hook-active? true))))
        "a Stop that is a re-entry after a block is left alone, so a deny cannot loop")
    (is (str/includes? (:turn/idle-on-human (enrich (stop))) "needs input: Alice"))))

(deftest a-lings-turn-is-not-even-read
  (let [reads (atom 0)
        source (reify q/ITurnSource
                 (ending-turn [_ _] (swap! reads inc) {:final-text a1-turn-end}))]
    (is (= (ling-stop) ((idle/enricher source) (ling-stop))))
    (is (zero? @reads) "a ling's Stop costs no transcript read")))

(deftest a-throwing-or-blind-source-judges-nothing
  (let [boom (reify q/ITurnSource (ending-turn [_ _] (throw (ex-info "down" {}))))]
    (is (= (stop) ((idle/enricher boom) (stop)))))
  (is (= (stop) ((idle/enricher (q/static-turn-source nil)) (stop))))
  (is (= (stop) ((idle/enricher (q/static-turn-source {:final-text nil})) (stop))))
  (testing "the predicate reads only the attached fact"
    (is (false? (idle/pred-idle-on-human (stop) {:match/shadow? false})))
    (is (false? (idle/pred-idle-on-human (assoc (stop) :turn/idle-on-human "   ")
                                           {:match/shadow? false})))
    (is (true? (idle/pred-idle-on-human (assoc (stop) :turn/idle-on-human "needs input: Alice")
                                        {:match/shadow? false})))))

(deftest a-bb-ling-turn-end-carried-in-the-event-is-read
  (testing "the mcp shape: the turn is in the event, no file read"
    (let [ev (assoc (stop) :turn/final-text a1-turn-end :turn/tool-calls []
                          :turn/prompt "keep going")]
      (is (str/includes? (:turn/idle-on-human ((idle/enricher (q/event-turn-source)) ev))
                         "needs input: Alice"))
      (is (idle? (engine/evaluate-all [enforcing-rule]
                                     ((idle/enricher (q/event-turn-source)) ev)))))))

;;; --- wiring ------------------------------------------------------------------

(deftest install-registers-through-the-resolved-engine
  (let [preds (atom {}) enrichers (atom {})
        resolve {'hive-guard.core.match/register-pred!           #(swap! preds assoc %1 %2)
                 'hive-knowledge.guard.addon/register-enricher!   #(swap! enrichers assoc %1 %2)
                 'hive-guard.core.match/unregister-pred!          #(swap! preds dissoc %)
                 'hive-knowledge.guard.addon/unregister-enricher! #(swap! enrichers dissoc %)}]
    (is (= {:pred? true :enricher? true}
           (idle/install! resolve (q/static-turn-source {:final-text a1-turn-end}))))
    (is (= #{idle/pred-key} (set (keys @preds))))
    (is (= #{idle/enricher-key} (set (keys @enrichers))))
    (let [e ((get @enrichers idle/enricher-key) (stop))]
      (is (true? ((get @preds idle/pred-key) e {:match/shadow? false}))))
    (idle/uninstall! resolve)
    (is (empty? @preds))
    (is (empty? @enrichers)))
  (is (= {:pred? false :enricher? false}
         (idle/install! (constantly nil) (q/static-turn-source nil)))))

(deftest the-post-init-hook-sits-beside-question-at-stop
  (let [hooks @(var-get #'hive-knowledge.init/post-init-hooks)
        ids   (mapv :id hooks)
        sym   (fn [id] (:sym (some #(when (= id (:id %)) %) hooks)))]
    (is (= 'hive-knowledge.guard.idle-on-human/register-preds!
           (sym :guard-idle-on-human-preds)))
    (is (= 'hive-knowledge.guard.question-at-stop/register-preds!
           (sym :guard-question-at-stop-preds)))
    (is (= (inc (.indexOf ids :guard-question-at-stop-preds))
           (.indexOf ids :guard-idle-on-human-preds))
        "registered immediately after the neighbour it mirrors")))

(deftest the-guard-rule-block-reads-back-as-the-rule
  (let [block (idle/guard-rule-block)
        edn   (second (re-find #"(?s)```guard-rule\s*\n(.*?)```" block))
        read  (edn/read-string edn)]
    (is (= idle/rule read))
    (is (gr/guard-rule read) "a valid GuardRule")
    (is (= #{:stop} (:rule/phases read)))
    (is (= #{:coordinator} (:rule/agent-kinds read)))
    (is (nil? (:rule/projects read)))
    (is (not (contains? read :rule/events)) ":rule/events is dropped (design 9b)")
    (is (true? (get-in read [:rule/match :match/shadow?])) "shadow mode ships ON")
    (is (= :warn (:rule/verdict read)) "and the verdict is a warn, never a deny")))
