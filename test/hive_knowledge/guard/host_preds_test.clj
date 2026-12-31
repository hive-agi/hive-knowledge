;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.host-preds-test
  "The host predicates plug into the open-core engine through its
   `register-pred!` seam, and judge what the engine alone cannot: who acts."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.host-preds :as host-preds]
            [clojure.test.check.generators :as gen]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- tool-call [tool input]
  {:guard/phase :pre-tool :guard/harness :mcp :tool/name tool :tool/input input})

(deftest the-host-predicates-register-through-the-engine-seam
  (let [ks [:pred/argv-by-agent :pred/ai-attribution :pred/ai-attribution-pattern
            :pred/argv-match-scripts :pred/git-identity-pattern]]
    (is (= (set ks) (set (host-preds/register-preds!))))
    (is (every? (gm/registered-preds) ks))
    (testing "the open-core builtins do not name them"
      (gm/register-builtin-preds!)
      (is (every? gm/known-pred? ks)))))

(deftest a-push-is-judged-on-who-runs-it
  (host-preds/register-preds!)
  (let [rule {:rule/id :test/no-ling-push
              :rule/match {:match/tool ["Bash"]
                           :match/pred :pred/argv-by-agent
                           :match/argv ["git" "push"]
                           :match/agent-allow-re "(?i)coordinator|hivemind"}}
        by   (fn [id cmd]
               (cond-> (tool-call "Bash" {:command cmd})
                 id (assoc :agent/id id)))]
    (testing "a ling that pushes is refused"
      (is (gm/matches? rule (by "ling-guard-push-by-agent-42" "git push")))
      (is (gm/matches? rule (by "ling-7" "git push origin feat/x"))))
    (testing "the coordinator pushes after review"
      (is (not (gm/matches? rule (by "coordinator" "git push"))))
      (is (not (gm/matches? rule (by "hivemind" "git push")))))
    (testing "the allow pattern must FULL-match, a ling named after it is still a ling"
      (is (gm/matches? rule (by "ling-coordinator-helper" "git push"))))
    (testing "no agent id is a human or coordinator session and stays free"
      (is (not (gm/matches? rule (by nil "git push"))))
      (is (not (gm/matches? rule (by "  " "git push")))))
    (testing "a ling committing is not pushing"
      (is (not (gm/matches? rule (by "ling-7" "git status"))))
      (is (not (gm/matches? rule (by "ling-7" "git commit -m x")))))
    (testing "a mention of the verb is not the verb"
      (is (not (gm/matches? rule (by "ling-7" "echo git push")))))
    (testing "no argv matches nothing"
      (is (not (gm/matches? (update rule :rule/match dissoc :match/argv)
                            (by "ling-7" "git push")))))
    (testing "an unparseable allow pattern matches nothing rather than throwing"
      (is (not (gm/matches? (assoc-in rule [:rule/match :match/agent-allow-re] "([unclosed")
                            (by "ling-7" "git push")))))))

(deftrifecta pred-argv-by-agent-contract
  hive-knowledge.guard.host-preds/pred-argv-by-agent
  {:golden-path "test/golden/guard/host-preds-argv-by-agent.edn"
   :apply?      true
   :cases       {:ling-push   [(tool-call "Bash" {:command "git push origin x"})
                               {:match/argv ["git" "push"] :match/agent-allow-re "(?i)coordinator"}]
                 :coord-push  [(assoc (tool-call "Bash" {:command "git push"}) :agent/id "coordinator")
                               {:match/argv ["git" "push"] :match/agent-allow-re "(?i)coordinator"}]
                 :no-argv     [(assoc (tool-call "Bash" {:command "git push"}) :agent/id "ling-1")
                               {}]
                 :human       [(tool-call "Bash" {:command "git push"})
                               {:match/argv ["git" "push"] :match/agent-allow-re "x"}]}
   :gen         (gen/fmap (fn [[ev ms]] [ev ms])
                          (gen/tuple
                           (gen/fmap (fn [[cmd id]] (cond-> (tool-call "Bash" {:command cmd})
                                                      id (assoc :agent/id id)))
                                     (gen/tuple (gen/elements ["git push" "git status" "ls"])
                                                (gen/one-of [(gen/return nil) gen/string-alphanumeric])))
                           (gen/fmap (fn [argv] (if argv {:match/argv argv :match/agent-allow-re "(?i)coord"} {}))
                                     (gen/one-of [(gen/return nil)
                                                  (gen/return ["git" "push"])]))))
   :pred        boolean?
   :num-tests   200
   :mutations   [["who-blind" (fn [_event match-spec]
                                (boolean (seq (:match/argv match-spec))))]]})
