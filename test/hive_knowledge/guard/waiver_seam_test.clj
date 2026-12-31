;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.waiver-seam-test
  "The waiver wired into `guard.addon/decide` (card 20260924165826-114cc6bd).
   The operator is a stub IConsent port injected through `:ask :consent`, so
   no test redefines a concretion. An agent can only ASK; a request that says
   who granted it is refused before the operator is even asked."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.waiver :as w]
            [hive-knowledge.host.cloak :as cloak]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each il/isolated-ledger)

(def ^:private rules
  [{:rule/id :t/deny-sed :rule/phases #{:pre-tool} :rule/match {:match/tool ["Bash"]}
    :rule/verdict :deny :rule/reason "no sed"}])

(defn- operator
  "A stub consent port answering `answer` and recording every request."
  [asked answer]
  (stub/asker :test (fn [req] (swap! asked conj req) answer)))

(defn- with-addon [consent f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test rules)]
                            :mode        :enforce
                            :ledger-path false
                            :ask         {:consent consent}})
      (f a)
      (finally (proto/shutdown! a)))))

(defn- bash [sid] {:tool "Bash" :input {:command "sed -i s/a/b/ f"} :session-id sid})

(defn- tool-call [a params]
  (let [res ((:handler (first (proto/tools a))) params)]
    (assoc (json/parse-string (get-in res [:content 0 :text]) true) ::error? (:isError res))))

(deftest an-agent-issued-grant-is-refused
  (let [asked (atom [])]
    (with-addon (operator asked (r/ok :granted))
      (fn [a]
        (doseq [k [:granted-by :granted_by :granted-at]]
          (testing (str "through the seam, with " k)
            (let [res (ga/request-waiver! {:session "s1" :rule "t/deny-sed" :minutes 5
                                           :reason "r" k :human})]
              (is (= :guard/waiver-self-grant (:error res))))))
        (testing "through the MCP tool"
          (let [out (tool-call a {"command" "waiver" "session" "s1" "rule" "all"
                                  "reason" "r" "granted_by" "human"})]
            (is (false? (:granted? out)))
            (is (= "guard/waiver-self-grant" (:error out)))
            (is (true? (::error? out)))))
        (is (empty? @asked) "a self-grant never reaches the operator")
        (is (= :deny (:guard/verdict (ga/decide :mcp (bash "s1")))) "and installs nothing")
        (is (empty? (ga/waivers)))))))

(deftest only-the-operators-yes-waives-a-deny
  (testing "no: nothing is installed, the deny stands"
    (let [asked (atom [])]
      (with-addon (operator asked (r/err :seal/denied {:message "no"}))
        (fn [_]
          (is (= :guard/waiver-refused
                 (:error (ga/request-waiver! {:session "s1" :rule "t/deny-sed" :reason "r"}))))
          (is (= 1 (count @asked)))
          (is (= :guard-ask (:kind (first @asked))))
          (is (= :deny (:guard/verdict (ga/decide :mcp (bash "s1")))))))))
  (testing "yes: the deny is waived for that session only, and counted"
    (let [asked (atom [])]
      (with-addon (operator asked (r/ok :granted))
        (fn [a]
          (let [d0 (ga/decide :mcp (bash "s1"))]
            (is (= :deny (:guard/verdict d0)))
            (is (str/includes? (:guard/reason d0) "project command=\"guard waiver\" session=s1 rule=t/deny-sed")
                "the deny reason names the call that asks"))
          (let [out (tool-call a {"command" "waiver" "session" "s1" "rule" "t/deny-sed"
                                  "minutes" 5 "reason" "the sed is on a generated file"})]
            (is (= 1 (count @asked)) "the question reached the operator's channel")
            (is (= "t/deny-sed" (:rule-id (first @asked))))
            (is (true? (:granted? out)))
            (is (= stub/approver (:approver out)))
            (is (= "test" (:channel out)))
            (is (= "t/deny-sed" (:rule out))))
          (is (= stub/approver (:waiver/granted-by (first (ga/waivers)))) "the approver the channel named")
          (let [d1 (ga/decide :mcp (bash "s1"))]
            (is (= :allow (:guard/verdict d1)))
            (is (true? (:guard/waived? d1)))
            (is (true? (:guard/enforcing? d1))))
          (is (= :deny (:guard/verdict (ga/decide :mcp (bash "s2")))) "another session still refused")
          (is (= {:active 1 :waived {:t/deny-sed 1}} (:waivers (ga/status))))
          (ga/revoke-waiver! "s1" :t/deny-sed)
          (is (= :deny (:guard/verdict (ga/decide :mcp (bash "s1")))) "revoked: refused again"))))))

(deftest agent-request-is-shape-checked
  (is (= :guard/waiver-invalid (:error (w/agent-request {:session "s" :rule "x/y"}))) "a reason is required")
  (is (= :guard/waiver-invalid (:error (w/agent-request {:session "s" :rule "x/y" :reason "r" :minutes 0}))))
  (is (= :guard/waiver-unwaivable
         (:error (w/agent-request {:session "s" :rule (str (symbol w/self-grant-rule-id)) :reason "r"}))))
  (is (= {:session-id "s" :rule :all :ttl-ms (* 3 60000) :reason "r"}
         (:ok (w/agent-request {:session "s" :rule "all" :minutes "3" :reason "r"})))))
