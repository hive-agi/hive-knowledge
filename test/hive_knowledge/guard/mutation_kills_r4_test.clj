;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-knowledge.guard.mutation-kills-r4-test
  "Round 4 of the guard mutation run (card 20261120182441-1bbe7dc2). These
   tests pin the waiver and ask contracts that survived rounds 1-3
   (hive-results/mutation/guards-20261120/after2-hk):
   - the self-grant rule's phase and tool list. Dropping either is a bypass:
     the rule then never fires on Bash, or on MCP bash.
   - a timed permission that a native asker hands to the floor never widens
     into a session permission.
   - the waiver value, and the data each refusal names.
   - what the operator is shown and told."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-dsl.result :as r]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.waiver :as w]
            [hive-knowledge.host.cloak :as consent]
            [hive-spi.guard.decision :as gd]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

;; ---------------------------------------------------------------- waiver: the self-grant rule

(deftest the-self-grant-rule-fires-before-every-agent-shell
  (testing "it judges the pre-tool phase; with no phase it would judge nothing"
    (is (= #{:pre-tool} (:rule/phases w/self-grant-rule))))
  (testing "it covers BOTH the harness Bash and the hive MCP bash"
    (is (= ["Bash" "mcp__hive__bash"] (get-in w/self-grant-rule [:rule/match :match/tool]))))
  (is (= {:rule/id w/self-grant-rule-id
          :rule/phases #{:pre-tool}
          :rule/match {:match/tool ["Bash" "mcp__hive__bash"]
                       :match/input-pattern w/grant-command-name}
          :rule/verdict :deny}
         (dissoc w/self-grant-rule :rule/reason)))
  (is (str/includes? (:rule/reason w/self-grant-rule) "hive-guard-grant <session> <rule> <minutes>")))

;; ---------------------------------------------------------------- waiver: the value and its refusals

(deftest a-waiver-records-when-it-was-granted
  (let [ev (stub/evidence {})]
    (is (= {:waiver/session-id "s" :waiver/rule :x/y :waiver/granted-by stub/approver
            :waiver/approved-via :stub-dialog :waiver/consent ev :waiver/granted-at 1000 :waiver/expires-at 1500}
           (w/waiver {:session-id "s" :rule :x/y :consent ev :granted-by :human} 1000 500))
        "the approver is the one the evidence names, never a literal the request carries")))

(deftest each-refusal-names-the-value-it-refused
  (is (= " " (:session-id (w/validate-shape {:session-id " " :rule :x/y}))))
  (is (= "x" (:rule (w/validate-shape {:session-id "s" :rule "x"}))))
  (is (= w/self-grant-rule-id (:rule (w/validate-shape {:session-id "s" :rule w/self-grant-rule-id}))))
  (is (= 0 (:ttl-ms (w/validate-shape {:session-id "s" :rule :x/y :ttl-ms 0}))))
  (is (= (inc w/max-ttl-ms) (:ttl-ms (w/validate-shape {:session-id "s" :rule :x/y :ttl-ms (inc w/max-ttl-ms)}))))
  (is (= :agent (:granted-by (w/validate-request {:session-id "s" :rule :x/y :granted-by :agent}))))
  (is (= {:granted-by :human}
         (:params (w/agent-request {:session "s" :rule "x/y" :reason "r" :granted-by :human :other 1}))))
  (is (= 0 (:minutes (w/agent-request {:session "s" :rule "x/y" :reason "r" :minutes 0})))))

(deftest the-waiver-request-call-asks-for-a-reason
  (let [call (w/request-call "s" :x/y 5)]
    (is (str/ends-with? call (str "command=\"guard waiver\" session=s rule=x/y minutes=5"
                                  " reason=\"<one line: why this refusal is wrong here>\"")))))

;; ---------------------------------------------------------------- ask: what the operator sees

(deftest the-consent-prompt-shows-the-call
  (is (= "{:command \"ls\"}"
         (:call (ask/consent-request (gd/ask "r" {:guard/rule-id :t/r})
                                     {:tool/name "Bash" :tool/input {:command "ls"}}))))
  (testing "a long call is cut to 240 chars, a call of exactly 240 is shown whole"
    (let [call-of (fn [s] (:call (ask/consent-request {} {:tool/input s})))
          exact   (apply str (repeat 238 "a"))      ; pr-str adds two quotes -> 240
          over    (apply str (repeat 239 "a"))]
      (is (= (pr-str exact) (call-of exact)))
      (is (= 240 (count (call-of over))))
      (is (= (str (subs (pr-str over) 0 237) "...") (call-of over))))))

(def ^:private scope-ask (gd/ask "outside the project" {:guard/rule-id :guard/session-project-scope}))
(def ^:private projects-of (constantly ["p"]))
(def ^:private input {:command "ls /elsewhere"})

(defn- native-event [] {:guard/harness :claude-code :session/id "s" :tool/name "Bash" :tool/input input})
(defn- floor-event [] {:guard/harness :mcp :session/id "s" :tool/name "Bash" :tool/input input})

(deftest the-grant-note-quotes-the-whole-permission-call
  (let [out (ask/resolve-ask scope-ask (native-event) {:now 0 :projects-of projects-of})]
    (is (str/includes? (:guard/reason out)
                       "command=\"guard permission\" session=s project=p duration=session reason=<why>"))))

(deftest a-floor-ask-says-a-yes-grants-the-session
  (let [seen (atom nil)
        no   (stub/asker :test (fn [rq] (reset! seen rq) (r/err :seal/denied {:message "nope"})))
        out  (ask/resolve-ask scope-ask (floor-event) {:now 0 :consent no :projects-of projects-of})]
    (is (= :deny (:guard/verdict out)))
    (testing "the refusal"
      (is (str/includes? (:guard/reason out) ask/session-note))
      (is (not (str/includes? (:guard/reason out) ask/per-call-note))))
    (testing "the prompt the operator read"
      (is (str/includes? (:reason @seen) ask/session-note))
      (is (not (str/includes? (:reason @seen) ask/per-call-note))))))

(deftest a-failed-consent-channel-says-why
  (testing "no channel"
    (is (str/includes? (:guard/reason (ask/resolve-ask scope-ask (floor-event) {:now 0}))
                       "no consent channel is configured"))
    (is (= "the operator did not grant the permission: no consent channel is configured"
           (:message (ask/request-permission! {:session "s" :project "p" :reason "r"} {})))))
  (testing "a channel that throws"
    (let [boom (stub/asker :test (fn [_] (throw (ex-info "down" {}))))]
      (is (str/includes? (:guard/reason (ask/resolve-ask scope-ask (floor-event) {:now 0 :consent boom}))
                         "down"))
      (is (str/includes? (:message (ask/request-permission! {:session "s" :project "p" :reason "r"}
                                                            {:consent boom}))
                         "down")))))

;; ---------------------------------------------------------------- ask: a timed permission stays timed

(deftest a-timed-permission-handed-to-the-floor-does-not-become-a-session-permission
  (let [yes (stub/asker :test (fn [_] (r/ok :granted)))
        g   (ask/request-permission! {:session "s" :project "p" :minutes 1 :reason "r"}
                                     {:consent yes :clock (constantly 0)})]
    (is (r/ok? g))
    (is (= 60000 (:expires-at (:ok g))))
    (testing "the native asker passes the already-permitted call on"
      (is (= :session (:guard/granted (ask/resolve-ask scope-ask (native-event)
                                                       {:now 100 :projects-of projects-of})))))
    (testing "a floor call with no session id is not the prompted call: it is not handed on (review step 3)"
      (is (nil? (:guard/granted (ask/resolve-ask scope-ask (dissoc (floor-event) :session/id)
                                                 {:now 200 :projects-of projects-of})))))
    (testing "after the timed permission lapses, nothing is left"
      (is (empty? (ask/permissions 60000)))
      (is (false? (ask/session-granted? {:session "s" :projects #{"p"}} 60000))))))
