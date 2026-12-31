;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.agent-judge-test
  "Who the guard judges as an agent. The friction this pins (2026-10-06): a
   ling's event carrying ling markers but no `:agent/id` was waved through
   `:guard/no-push-by-ling`. Ling markers now judge the event whatever its
   id; no id and no marker is still a free human or coordinator session."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.guard.agent-judge :as aj]
            [hive-guard.core.match :as gm]
            [hive-test.trifecta :refer [deftrifecta]]
            [hive-knowledge.guard.host-preds :as host-preds]))

(def ^:private allow "(?i)(coordinator|hivemind)(:.*)?")
(def ^:private spec {:match/agent-allow-re allow})

(def ^:private cases
  {:human                 [{} spec]
   :ling-id               [{:agent/id "ling-7"} spec]
   :coordinator           [{:agent/id "coordinator:241994"} spec]
   :hivemind              [{:agent/id "hivemind"} spec]
   :blank-id              [{:agent/id "  "} spec]
   :depth-no-id           [{:ling/depth 1} spec]
   :credential-no-id      [{:ling/credential? true} spec]
   :depth-zero-no-id      [{:ling/depth 0} spec]
   :credential-false      [{:ling/credential? false} spec]
   :marked-claims-coord   [{:agent/id "coordinator:1" :ling/depth 2} spec]
   :marked-no-allow       [{:ling/depth 1} {}]
   :marked-bad-allow      [{:ling/credential? true} {:match/agent-allow-re "("}]
   :ling-id-no-allow      [{:agent/id "ling-7"} {}]})

(def ^:private gen-event
  (gen/let [id    (gen/elements [nil "" "  " "ling-7" "coordinator:9" "hivemind" "swarm-x"])
            depth (gen/elements [nil 0 1 2 -1 "1"])
            cred  (gen/elements [nil true false])]
    (cond-> {}
      (some? id)    (assoc :agent/id id)
      (some? depth) (assoc :ling/depth depth)
      (some? cred)  (assoc :ling/credential? cred))))

(def ^:private gen-spec
  (gen/elements [spec {} {:match/agent-allow-re "("}]))

(defn- expected
  "The contract, restated independently of the subject."
  [event match-spec]
  (let [p (:match/agent-allow-re match-spec)]
    (boolean
     (and (= allow p)
          (or (and (integer? (:ling/depth event)) (pos? (:ling/depth event)))
              (true? (:ling/credential? event))
              (let [id (:agent/id event)]
                (and (string? id) (not (str/blank? id))
                     (not (re-matches (re-pattern allow) id)))))))))

(deftrifecta judged-agent-law
  hive-knowledge.guard.agent-judge/judged-agent?
  {:golden-path "test/golden/guard/agent-judge.edn"
   :apply?      true
   :cases       cases
   :gen         (gen/tuple gen-event gen-spec)
   :pred        boolean?
   :num-tests   300
   :mutations   [["fails-open-without-id"
                  (fn [event match-spec]
                    (let [id (:agent/id event)
                          p  (:match/agent-allow-re match-spec)]
                      (boolean (and (= allow p) (string? id) (not (str/blank? id))
                                    (not (re-matches (re-pattern allow) id))))))]
                 ["id-allow-beats-markers"
                  (fn [event match-spec]
                    (let [id (:agent/id event)]
                      (boolean (and (= allow (:match/agent-allow-re match-spec))
                                    (not (and (string? id) (re-matches (re-pattern allow) id)))
                                    (or (pos-int? (:ling/depth event))
                                        (true? (:ling/credential? event))
                                        (and (string? id) (not (str/blank? id))))))))]
                 ["depth-zero-is-a-ling"
                  (fn [event match-spec]
                    (boolean (and (= allow (:match/agent-allow-re match-spec))
                                  (or (contains? event :ling/depth)
                                      (true? (:ling/credential? event))))))]]})

(deftest judged-agent-matches-the-restated-contract
  (doseq [[label [event match-spec]] cases]
    (testing label
      (is (= (expected event match-spec) (aj/judged-agent? event match-spec))))))

(deftest no-push-by-ling-refuses-a-marked-ling-without-an-id
  (let [rule {:rule/match {:match/tool ["Bash" "mcp__hive__bash" "bash"]
                           :match/pred :pred/argv-by-agent
                           :match/argv ["git" "push"]
                           :match/agent-allow-re allow}}
        push (fn [extra]
               (merge {:guard/phase :pre-tool :guard/harness :claude-code
                       :tool/name "Bash" :tool/input {:command "git push origin swarm/x"}}
                      extra))]
    (testing "fail closed: ling markers, no id"
      (is (gm/matches? rule (push {:ling/depth 1})))
      (is (gm/matches? rule (push {:ling/credential? true}))))
    (testing "an id that names a ling is still refused"
      (is (gm/matches? rule (push {:agent/id "ling-7"}))))
    (testing "the coordinator and a human session stay free"
      (is (not (gm/matches? rule (push {:agent/id "coordinator:1"}))))
      (is (not (gm/matches? rule (push {})))))
    (testing "a ling's non-push command is not refused"
      (is (not (gm/matches? rule (assoc (push {:ling/depth 1})
                                        :tool/input {:command "git status"})))))))
