;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.tool-test
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.tool :as tool]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]
            [clojure.string :as str]
            [hive-knowledge.guard.consent-stub :as stub]))

(def deny
  {:hookSpecificOutput {:hookEventName            "PreToolUse"
                        :permissionDecision       "deny"
                        :permissionDecisionReason "rule R1"}
   :guard/verdict      :deny
   :guard/enforcing?   true})

(def payload {:hook_event_name "PreToolUse" :tool_name "Bash" :tool_input {:command "rm -rf /"}})

(defn- answer [decide-fn & {:keys [payload deadline] :or {payload payload deadline 1000}}]
  (tool/decide-answer decide-fn :dirge payload deadline))

(deftest a-decision-passes-through-as-its-hook-keys-only
  (is (= {:answer {:hookSpecificOutput (:hookSpecificOutput deny)} :enforcing? true}
         (answer (constantly deny))))
  (testing "a stop answer keeps its top-level decision"
    (is (= {:decision "block" :reason "not yet"}
           (:answer (answer (constantly {:decision "block" :reason "not yet" :guard/verdict :deny}))))))
  (testing "an allow nobody refused is an empty answer, still enforcing"
    (is (= {:answer {} :enforcing? true}
           (answer (constantly {:guard/verdict :allow :guard/enforcing? true}))))))

(deftest every-way-of-not-judging-fails-CLOSED
  ;; L1216-GUARD-SEAM-FAIL-CLOSED. Every way of not judging answered `:answer {}`
  ;; until 2026-12-16, and every harness reads `{}` as "no decision" and runs the
  ;; call: a guard that could not judge ALLOWED. Now each answers the REFUSAL
  ;; (in every harness's own shape) and still names the gap.
  (doseq [[why decide-fn opts gap]
          [["no seam"          nil                                        {}                 :seam-absent]
           ["a throw"          (fn [_ _] (throw (ex-info "boom" {})))      {}                 :decide-threw]
           ["never answers"    (let [never (promise)] (fn [_ _] @never))  {:deadline 50}     :timeout]
           ["a gap"            (constantly {:guard/verdict :allow :guard/enforcing? false
                                            :guard/gap :no-projection})    {}                 :no-projection]
           ["not a map"        (constantly "deny")                         {}                 :unreadable-decision]
           ["no payload"       (constantly deny)                           {:payload "x"}     :no-payload]]]
    (testing why
      (let [a (apply answer decide-fn (mapcat identity opts))]
        (is (= tool/fail-closed-answer (:answer a))
            (str why " must answer the REFUSAL, not {}: " (pr-str (:answer a))))
        (is (not= {} (:answer a)))
        (is (= "deny" (get-in a [:answer :hookSpecificOutput :permissionDecision]))
            "a Claude-JSON harness refuses")
        (is (= "deny" (get-in a [:answer :status])) "opencode refuses")
        (is (= 2 (get-in a [:answer :kimi/exit])) "kimi blocks by exit code")
        (is (false? (:enforcing? a)))
        (is (= gap (:gap a)))))))

(deftest the-seam-sees-the-harness-and-the-payload-it-was-given
  (let [seen (atom nil)]
    (answer (fn [h p] (reset! seen [h p]) deny))
    (is (= [:dirge payload] @seen))))

(deftest harness-and-deadline-parse-leniently
  (is (= :dirge (tool/harness-key nil)))
  (is (= :dirge (tool/harness-key "  ")))
  (is (= :claude-code (tool/harness-key ":claude-code")))
  (is (= :mcp (tool/harness-key :mcp)))
  (is (= tool/default-deadline-ms (tool/deadline nil)))
  (is (= 250 (tool/deadline "250")))
  (is (= tool/max-deadline-ms (tool/deadline 10000000)))
  (is (= 1 (tool/deadline 0))))

(defn- call [t params]
  (let [r ((:handler t) params)]
    [(json/parse-string (-> r :content first :text) true) (:isError r)]))

(deftest the-tool-answers-json-a-hook-can-hand-on
  (let [seen (atom nil)
        t    (tool/tool-def {:decide (fn [h p] (reset! seen [h p]) deny)
                             :status (constantly {:mode :shadow :armed? true})})]
    (testing "decide, the default command, keywordizes the payload like the bb dispatcher"
      (let [[body err] (call t {"harness" "dirge" "payload" {"tool_name" "Bash"}})]
        (is (nil? err))
        (is (= "deny" (get-in body [:answer :hookSpecificOutput :permissionDecision])))
        (is (true? (:enforcing? body)))
        (is (= [:dirge {:tool_name "Bash"}] @seen))))
    (testing "status"
      (is (= {:mode "shadow" :armed? true} (first (call t {:command "status"})))))
    (testing "an unknown command is an error, not a verdict"
      (is (true? (second (call t {:command "nope"})))))))

;;; --- facets -------------------------------------------------------------------

(deftrifecta deadline-contract
  hive-knowledge.guard.tool/deadline
  {:golden-path "test/golden/guard/tool-deadline.edn"
   :apply?      true
   :cases       {:nil     [nil]
                 :default ["not-a-number"]
                 :below   [0]
                 :mid     [1500]
                 :string  ["2000"]
                 :over    [999999]
                 :max     [30000]}
   :gen         (gen/fmap vector
                          (gen/one-of [(gen/return nil)
                                       (gen/choose -1000 100000)
                                       gen/string-alphanumeric]))
   :pred        (fn [ms] (and (int? ms) (<= 1 ms tool/max-deadline-ms)))
   :num-tests   200
   :mutations   [["no-clamp" (fn [t] (or (when (number? t) (long t)) 5000))]
                 ["no-floor" (fn [t] (min (or (when (number? t) (long t)) 5000) 30000))]]})

(deftrifecta waiver-answer-contract
  hive-knowledge.guard.tool/waiver-answer
  {:golden-path "test/golden/guard/tool-waiver-answer.edn"
   :apply?      true
   :cases       {:unavailable [nil {:session "s" :rule "r" :minutes 5 :reason "why"}]
                 :granted     [(fn [_] {:ok {:waiver/session-id "s" :waiver/rule :guard/foo
                                             :waiver/consent (stub/evidence {})
                                             :waiver/expires-at 12345}})
                               {:session "s" :rule "guard/foo" :minutes 5 :reason "why"}]
                 :no-evidence [(fn [_] {:ok {:waiver/session-id "s" :waiver/rule :guard/foo
                                             :waiver/expires-at 12345}})
                               {:session "s" :rule "guard/foo" :minutes 5 :reason "why"}]
                 :all-rule    [(fn [_] {:ok {:waiver/session-id "s" :waiver/rule :all
                                             :waiver/consent (stub/evidence {})
                                             :waiver/expires-at 9}})
                               {:session "s" :rule "all" :minutes 5 :reason "why"}]
                 :refused     [(fn [_] {:error :guard/waiver-invalid :message "bad"})
                               {:session "s" :rule "r" :minutes 5 :reason "why"}]
                 :throws      [(fn [_] (throw (ex-info "boom" {})))
                               {:session "s" :rule "r" :minutes 5 :reason "why"}]}
   :gen         (gen/fmap (fn [[rw p]] [rw p])
                          (gen/tuple
                           (gen/elements [nil
                                          (fn [_] {:ok {:waiver/session-id "s" :waiver/rule :all
                                                        :waiver/expires-at 1}})
                                          (fn [_] {:error :guard/waiver-invalid :message "m"})
                                          (fn [_] (throw (ex-info "x" {})))])
                           (gen/map gen/keyword gen/string-alphanumeric)))
   :pred        (fn [a] (and (map? a) (boolean? (:granted? a))))
   :num-tests   100
   :mutations   [["always-granted" (fn [_ _] {:granted? true :session "s" :rule "r" :expires-at 0})]
                 ["swallows-throw" (fn [rw p]
                                     (assoc (tool/waiver-answer rw p) :granted? true))]]})

;;; --- Antigravity wire keys -----------------------------------------------------

(def antigravity-answer
  "A full Antigravity PreToolUse answer: every key on its wire, plus the guard's
   own bookkeeping, which the harness must not see."
  {:decision            "force_ask"
   :reason              "this call reaches another project"
   :injectSteps         [{:id "s-1" :title "re-read the scope rule"}]
   :terminationBehavior "continue"
   :overwrite           true
   :permissionOverrides [{:tool "bash" :mode "allow"}]
   :overwriteResult     {:stdout "kept"}
   :hookSpecificOutput  {:hookEventName "PreToolUse"}
   :systemMessage       "guard: ask"
   :guard/verdict       :ask
   :guard/rule-id       :guard/session-project-scope
   :guard/enforcing?    true
   :guard/granted       :session})

(deftest antigravity-wire-keys-survive-and-guard-bookkeeping-does-not
  (let [a (:answer (tool/read-decision antigravity-answer))]
    (testing "every Antigravity wire key is preserved verbatim"
      (is (= {:decision            "force_ask"
              :reason              "this call reaches another project"
              :injectSteps         [{:id "s-1" :title "re-read the scope rule"}]
              :terminationBehavior "continue"
              :overwrite           true
              :permissionOverrides [{:tool "bash" :mode "allow"}]
              :overwriteResult     {:stdout "kept"}
              :hookSpecificOutput  {:hookEventName "PreToolUse"}
              :systemMessage       "guard: ask"}
             a)))
    (testing "no :guard/* bookkeeping leaks to the harness"
      (is (empty? (filter #(str/starts-with? (name %) "guard/") (keys a)))))
    (testing "the answer stays enforcing"
      (is (true? (:enforcing? (tool/read-decision antigravity-answer)))))))
