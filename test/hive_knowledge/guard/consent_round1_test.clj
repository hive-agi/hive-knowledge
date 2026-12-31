;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent-round1-test
  "Review 20261204185354-1ce6b7a8 (NO-SHIP on 428776b), its six-step fix
   list, one deftest per step, in the review's order. Each states the
   review's expected value.

   No var is redefined. Operators are stub IConsent ports passed as values;
   the :claude-code projection is a stub registered in the guard registry,
   the way hive-claude registers its own; the ledger is isolated."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.consent :as gc]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.permission :as p]
            [hive-knowledge.guard.tool :as tool]
            [hive-knowledge.host.cloak :as cloak]
            [hive-spi.guard.ports :as gp]
            [malli.core :as m]))

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

(def ^:private scope-ask
  {:guard/verdict :ask :guard/rule-id :guard/session-project-scope :guard/reason "outside"})

(defn- projects-of [_ _] #{"px"})

(defn- counting-no
  "A consent port that counts every question and declines it."
  [asks]
  (cloak/local-asker :notify (fn [_] (swap! asks inc) (r/err :consent/declined {:message "declined"}))))

(defn- hook-event [sid & {:as more}]
  (merge {:guard/harness :claude-code :guard/phase :pre-tool :session/id sid
          :tool/name "mcp__hive__memory" :tool/input {:command "query" :scope "px"}}
         more))

(defn- floor-event [sid]
  {:guard/harness :mcp :guard/phase :pre-tool :session/id sid
   :tool/name "memory" :tool/input {:command "query" :scope "px"}})

(defn- opts [consent now]
  {:consent consent :now now :projects-of projects-of})

;;; --- step 1: the native handoff never writes a Permission --------------------

(deftest step1-a-native-yes-writes-no-permission
  (testing "A: the prompt, then the identical floor call"
    (let [asks (atom 0) no (counting-no asks)]
      (ask/resolve-ask scope-ask (hook-event "s-agent") (opts no 0))
      (ask/resolve-ask scope-ask (floor-event "s-agent") (opts no 1))
      (is (= [] (ask/permissions 2)) "expected (ask/permissions now) = []")
      (is (= 1 @asks) "since round 2 the floor call is asked (review 20261204195452-7e756fa9)")))
  (ask/clear-asks!)
  (testing "B: the prompt with a tool-use id, then that call's PostToolUse"
    (let [asks (atom 0) no (counting-no asks)]
      (ask/resolve-ask scope-ask (hook-event "s-agent" :tool/use-id "tu-1") (opts no 0))
      (ask/resolve-ask {:guard/verdict :allow}
                       (hook-event "s-agent" :tool/use-id "tu-1" :guard/phase :post-tool)
                       (opts no 1))
      (is (= [] (ask/permissions 2)) "expected (ask/permissions now) = []"))))

;;; --- step 2: a Permission without Evidence does not validate ------------------

(deftest step2-a-permission-needs-evidence
  (is (false? (m/validate p/Permission {:session "s" :project "p" :duration :session
                                         :granted-by :human :granted-at 0 :expires-at nil}))
      "expected false")
  (is (thrown? clojure.lang.ArityException
               (p/grant {:session "s" :project "p" :duration :session} 0))
      "grant's 2-arity, the evidence-free one, is gone")
  (testing "a session grant without evidence writes nothing"
    (ask/grant-session! {:session "s" :projects #{"p"}} 0)
    (is (= [] (ask/permissions 1)))))

;;; --- step 3: a native prompt is keyed by its session --------------------------

(deftest step3-a-prompt-for-one-session-is-not-another-sessions-yes
  (let [asks (atom 0) no (counting-no asks)]
    (ask/resolve-ask scope-ask (hook-event "s-A") (opts no 0))
    (let [d (ask/resolve-ask scope-ask (floor-event "s-B") (opts no 1))]
      (is (= :deny (:guard/verdict d)) "expected the s-B floor call :deny")
      (is (= 1 @asks) "expected 1 human ask"))))

;;; --- step 4: an agent cannot forge the native prompt over the guard tool ------

(def ^:private memory-ask
  [{:rule/id :t/ask-memory :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["memory" "mcp__hive__memory"]}
    :rule/verdict :ask :rule/reason "memory asks"}])

(def ^:private claude-projection
  "A stub :claude-code projection, registered the way hive-claude registers
   its own: decodes the Claude hook JSON keys this test sends."
  (reify gp/IGuardProjection
    (harness-id [_] :claude-code)
    (decode-event [_ raw]
      {:guard/harness :claude-code :guard/phase :pre-tool
       :session/id (:session_id raw) :tool/name (:tool_name raw) :tool/input (:tool_input raw)})
    (encode-decision [_ d] d)
    (render-config [_ _] {:files [] :notes []})))

(defn- with-guard [consent f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test memory-ask)]
                            :mode        :enforce
                            :ledger-path false
                            :ask         {:consent consent}})
      (registry/register! claude-projection)
      (f a)
      (finally (proto/shutdown! a)))))

(defn- guard-tool [a params]
  (json/parse-string (get-in ((:handler (first (proto/tools a))) params) [:content 0 :text]) true))

(def ^:private floor-raw {:tool "memory" :input {:command "query"} :session-id "s1"})

(deftest step4-a-forged-native-prompt-is-refused
  (let [asks (atom 0)]
    (with-guard (counting-no asks)
      (fn [a]
        (is (= :deny (:guard/verdict (ga/decide :mcp floor-raw))))
        (is (= 1 @asks))
        (let [out (guard-tool a {"command" "decide" "harness" "claude-code"
                                 "payload" {"session_id" "s1" "tool_name" "mcp__hive__memory"
                                            "tool_input" {"command" "query"}}})]
          ;; FAIL CLOSED (2026-12-16): a forged native prompt used to answer
          ;; `:answer {}` — which every harness reads as no decision and ALLOWS.
          ;; The refusal is the answer, in the harness's own shape.
          (is (= {:answer tool/fail-closed-answer
                  :enforcing? true :gap "native-harness-refused"}
                 out)
              "a native-harness decide over MCP is REFUSED, never answered {}"))
        (is (= :deny (:guard/verdict (ga/decide :mcp floor-raw))) "expected the next floor call :deny")
        (is (= 2 @asks) "expected asks = 2")))))

;;; --- step 5: an Error from a consent port is a refusal, never a gap -----------

(defn- erroring [] (cloak/local-asker :notify (fn [_] (throw (AssertionError. "x")))))

(defmacro ^:private caught [& body]
  `(try ~@body (catch Throwable t# {:escaped (.getName (class t#))})))

(deftest step5-an-error-is-a-refusal
  (let [q {:kind :guard-ask :tool "t" :call "c" :rule-id "r/x" :reason "why"}]
    (is (= {:error :consent/refused :reason :channel-failed}
           (select-keys (caught (gc/ask! (erroring) q)) [:error :reason :escaped]))
        "expected {:error :consent/refused :reason :channel-failed}"))
  (is (= :deny (:guard/verdict (caught (ask/resolve-ask scope-ask (floor-event "s1") (opts (erroring) 0)))))
      "expected resolve-ask :deny")
  (is (= {:error :guard/permission-refused :reason :channel-failed}
         (select-keys (caught (ask/request-permission! {:session "s" :project "p" :reason "r"}
                                                       {:consent (erroring)}))
                      [:error :reason :escaped])))
  (is (false? (:granted? (caught (tool/permission-answer (fn [_] (throw (AssertionError. "x")))
                                                         {:session "s" :project "p" :reason "r"})))))
  (with-guard (erroring)
    (fn [a]
      (is (= {:error :guard/waiver-refused :reason :channel-failed}
             (select-keys (caught (ga/request-waiver! {:session "s1" :rule "t/ask-memory" :reason "r"}))
                          [:error :reason :escaped])))
      (let [out (guard-tool a {"command" "decide" "harness" "mcp"
                               "payload" {"tool" "memory" "input" {"command" "query"} "session_id" "s1"}})]
        (is (not (contains? out :gap)) "expected decide-answer has no :gap")
        (is (true? (:enforcing? out)))))))

;;; --- step 6: evidence must be fresh -------------------------------------------

(defn- answering-evidence [asked answered]
  (cloak/local-asker :notify
                     (fn [req] (r/ok {:consent/channel :notify :consent/surface :desktop
                                      :consent/approver "op@desktop" :consent/answer :allow
                                      :consent/human-surface? true :consent/asked-at asked
                                      :consent/answered-at answered :consent/request req}))))

(deftest step6-evidence-outside-the-ask-is-refused
  (let [q {:kind :guard-ask :tool "t" :call "c" :rule-id "r/x" :reason "why"}
        now (System/currentTimeMillis)]
    (doseq [[label asked answered] [["future" 9999999999999 9999999999999]
                                    ["zero" 0 0]
                                    ["negative" -5 -1]]]
      (testing label
        (is (= {:error :consent/refused :reason :no-evidence}
               (select-keys (gc/ask! (answering-evidence asked answered) q) [:error :reason]))
            "expected refused, no-evidence")))
    (testing "control: answered during the ask"
      (let [during (cloak/local-asker
                    :notify
                    (fn [req] (let [t (System/currentTimeMillis)]
                                (r/ok {:consent/channel :notify :consent/surface :desktop
                                       :consent/approver "op@desktop" :consent/answer :allow
                                       :consent/human-surface? true :consent/asked-at t
                                       :consent/answered-at t :consent/request req}))))]
        (is (r/ok? (gc/ask! during q)))
        (is (<= now (System/currentTimeMillis)))))))
