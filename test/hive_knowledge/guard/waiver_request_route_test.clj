;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.waiver-request-route-test
  "The waiver request a refusal names is reachable (friction
   20261116141045-692382aa): the guard addon contributes its request verbs
   to a visible root through the hive-addon command registry, the store the
   host routes `project command=\"guard waiver\"` through, and the refusal
   footer spells exactly that call.

   Reached the way the host reaches it: the handler is read back out of the
   registry. The operator is a stub IConsent port injected through
   `:ask :consent` and the clock is the addon's `:clock` port, so nothing is
   redefined and nothing sleeps. Only an explicit yes grants; a no, no
   answer, a throw, any other answer and no channel all refuse."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-addon.registry.commands :as addon-cmds]
            [hive-dsl.result :as r]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.request-route :as route]
            [hive-knowledge.guard.waiver :as w]
            [hive-knowledge.host.cloak :as cloak]
            [hive-knowledge.guard.consent-stub :as stub]))

(use-fixtures :each il/isolated-ledger)

(def ^:private minute 60000)

(def ^:private t0 1800000000000)

(def ^:private rules
  [{:rule/id :t/deny-sed :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "sed "}
    :rule/verdict :deny :rule/reason "no sed"}
   {:rule/id :t/deny-awk :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["Bash"] :match/input-pattern "awk "}
    :rule/verdict :deny :rule/reason "no awk"}])

(defn- operator
  "A stub consent port: records every request and answers with `answer-fn`."
  [asked answer-fn]
  (stub/asker :test (fn [req] (swap! asked conj req) (answer-fn req))))

(defn- with-addon
  "Run (f addon) with the guard addon mounted over `rules`, asking the
   operator through `ask` (the addon's :ask config) at the clock `now`."
  [ask now f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test rules)]
                            :mode        :enforce
                            :ledger-path false
                            :clock       (fn [] @now)
                            :ask         ask})
      (f a)
      (finally (proto/shutdown! a)))))

(defn- routed
  "The handler the registry routes `<root> command=\"<subdomain> <verb>\"` to."
  [verb]
  (get-in (addon-cmds/get-commands route/root) [route/subdomain :handler (keyword verb)]))

(defn- ask-route
  "Call request verb `verb` the way the host does, the answer decoded."
  [verb params]
  (let [res ((routed verb) (assoc params :command (route/command verb)))]
    (assoc (json/parse-string (:text res) true) ::error? (boolean (:isError res)))))

(defn- bash [sid cmd] {:tool "Bash" :input {:command cmd} :session-id sid})

(defn- verdict [sid cmd] (:guard/verdict (ga/decide :mcp (bash sid cmd))))

(defn- footer-call
  "The call between the backticks of a deny reason's footer."
  [reason]
  (subs reason (inc (str/index-of reason "`")) (str/last-index-of reason "`")))

(defn- parse-call
  "{:root :command :params} of a footer call; :params are its k=v pairs
   before `reason=`."
  [call]
  (let [root    (subs call 0 (str/index-of call " "))
        cmd-at  (+ (str/index-of call "command=\"") (count "command=\""))
        cmd-end (str/index-of call "\"" cmd-at)
        args    (str/trim (subs call (inc cmd-end) (str/index-of call " reason=")))]
    {:root    root
     :command (subs call cmd-at cmd-end)
     :params  (into {} (map (fn [kv] (let [[k v] (str/split kv #"=" 2)] [(keyword k) v])))
                    (str/split args #" "))}))

(deftest the-refusal-names-a-verb-the-registry-routes
  (let [now (atom t0) asked (atom [])]
    (with-addon {:consent (operator asked (constantly (r/ok :granted)))} now
      (fn [_]
        (testing "both request verbs are contributed to the visible root, and nothing else"
          (is (= (set (map keyword route/verbs))
                 (set (keys (get-in (addon-cmds/get-commands route/root) [route/subdomain :handler])))))
          (is (every? (comp fn? routed) route/verbs)))
        (let [d    (ga/decide :mcp (bash "s1" "sed -i s/a/b/ f"))
              call (footer-call (:guard/reason d))
              {:keys [root command params]} (parse-call call)]
          (is (= :deny (:guard/verdict d)))
          (is (= (w/request-call "s1" :t/deny-sed ga/waiver-hint-minutes) call))
          (testing "the footer's root and command are a route the registry holds"
            (is (= route/root root))
            (is (= (route/command "waiver") command))
            (is (fn? (routed (second (str/split command #" "))))))
          (testing "and calling it exactly as printed asks, and on yes grants"
            (let [out (ask-route "waiver" (assoc params :reason "the sed edits a generated file"))]
              (is (true? (:granted? out)))
              (is (false? (::error? out))))
            (is (= 1 (count @asked)))
            (is (= :allow (verdict "s1" "sed -i s/a/b/ f")))))))
    (testing "shutdown retracts the route"
      (is (nil? (get (addon-cmds/get-commands route/root) route/subdomain))))))

(deftest a-yes-grants-for-that-session-and-rule-until-it-expires
  (let [now (atom t0) asked (atom [])]
    (with-addon {:consent (operator asked (constantly (r/ok :granted)))} now
      (fn [_]
        (let [out (ask-route "waiver" {:session "s1" :rule "t/deny-sed" :minutes 5
                                       :reason "the sed edits a generated file"})]
          (is (true? (:granted? out)))
          (is (= "s1" (:session out)))
          (is (= "t/deny-sed" (:rule out)))
          (is (= (+ t0 (* 5 minute)) (:expires-at out))))
        (testing "the operator was asked about exactly that session, rule and duration"
          (is (= [{:kind :guard-ask :tool "a guard waiver"
                   :call "for session s1: rule t/deny-sed stops refusing for 5 min"
                   :rule-id "t/deny-sed" :reason "the sed edits a generated file"}]
                 @asked)))
        (is (= stub/approver (:waiver/granted-by (first (ga/waivers)))))
        (is (= :allow (verdict "s1" "sed -i s/a/b/ f")))
        (testing "scoped: another session, and another rule of the same session, still refuse"
          (is (= :deny (verdict "s2" "sed -i s/a/b/ f")))
          (is (= :deny (verdict "s1" "awk '{print}' f"))))
        (testing "still active one ms before expiry"
          (reset! now (+ t0 (* 5 minute) -1))
          (is (= :allow (verdict "s1" "sed -i s/a/b/ f"))))
        (testing "expired: refused again, and gone from the active set"
          (reset! now (+ t0 (* 5 minute)))
          (is (= :deny (verdict "s1" "sed -i s/a/b/ f")))
          (is (empty? (ga/waivers))))))))

(deftest anything-short-of-an-explicit-yes-refuses
  (doseq [[label answer-fn] [[:no        (constantly (r/err :seal/denied {:message "declined"}))]
                             [:timeout   (constantly (r/err :seal/denied {:message "no answer"}))]
                             [:throws    (fn [_] (throw (ex-info "the channel died" {})))]
                             [:nil       (constantly nil)]
                             [:other-ok  (constantly (r/ok :maybe))]]]
    (testing label
      (let [now (atom t0) asked (atom [])]
        (with-addon {:consent (operator asked answer-fn)} now
          (fn [_]
            (let [out (ask-route "waiver" {:session "s1" :rule "t/deny-sed" :minutes 5 :reason "r"})]
              (is (false? (:granted? out)))
              (is (= "guard/waiver-refused" (:error out)))
              (is (true? (::error? out))))
            (is (= 1 (count @asked)) "the operator was asked")
            (is (empty? (ga/waivers)) "and nothing was installed")
            (is (= :deny (verdict "s1" "sed -i s/a/b/ f"))))))))
  (testing "no consent channel: refused, nothing installed"
    (let [now (atom t0)]
      (with-addon {:channel "none"} now
        (fn [_]
          (let [out (ask-route "waiver" {:session "s1" :rule "t/deny-sed" :minutes 5 :reason "r"})]
            (is (false? (:granted? out)))
            (is (= "guard/waiver-refused" (:error out))))
          (is (empty? (ga/waivers)))
          (is (= :deny (verdict "s1" "sed -i s/a/b/ f"))))))))

(deftest an-agent-cannot-grant-through-the-route
  (let [now (atom t0) asked (atom [])]
    (with-addon {:consent (operator asked (constantly (r/ok :granted)))} now
      (fn [_]
        (doseq [k [:granted_by :granted-by :granted_at]]
          (let [out (ask-route "waiver" {:session "s1" :rule "all" :reason "r" k "human"})]
            (is (false? (:granted? out)))
            (is (= "guard/waiver-self-grant" (:error out)))))
        (is (empty? @asked) "a self-grant never reaches the operator")
        (is (empty? (ga/waivers)))))))

(deftest minutes-are-capped
  (let [now (atom t0) asked (atom [])]
    (with-addon {:consent (operator asked (constantly (r/ok :granted)))} now
      (fn [_]
        (let [out (ask-route "waiver" {:session "s1" :rule "t/deny-sed" :minutes 600 :reason "r"})]
          (is (true? (:granted? out)))
          (is (= (+ t0 (* w/max-request-minutes minute)) (:expires-at out))))
        (is (str/ends-with? (:call (first @asked)) (str "for " w/max-request-minutes " min"))
            "the operator is asked about the capped duration, not the one requested")
        (testing "at and under the cap the request stands"
          (is (= (* 60 minute) (:ttl-ms (:ok (w/agent-request {:session "s" :rule "x/y" :minutes 60 :reason "r"})))))
          (is (= (* 45 minute) (:ttl-ms (:ok (w/agent-request {:session "s" :rule "x/y" :minutes "45" :reason "r"})))))
          (is (= w/default-ttl-ms (:ttl-ms (:ok (w/agent-request {:session "s" :rule "x/y" :reason "r"}))))))
        (is (= :guard/waiver-invalid
               (:error (w/agent-request {:session "s" :rule "x/y" :minutes -5 :reason "r"}))))))))

(deftest a-yes-returns-the-waiver-for-the-canonical-session
  (doseq [sid ["coordinator:343508da" "343508da-c714-4b2e-9f1a-0123456789ab"]]
    (let [now (atom t0) asked (atom [])]
      (with-addon {:consent (operator asked (constantly (r/ok :granted)))} now
        (fn [_]
          (let [out (ask-route "waiver" {:session sid :rule "t/deny-sed" :minutes 5 :reason "arquivo gerado"})]
            (is (true? (:granted? out)) (pr-str out))
            (is (= sid (:session out)))
            (is (= :allow (verdict "coordinator:343508da" "sed -i s/a/b/ f")))
            (is (= :allow (verdict "343508da-c714-4b2e-9f1a-0123456789ab" "sed -i s/a/b/ f")))))))))
