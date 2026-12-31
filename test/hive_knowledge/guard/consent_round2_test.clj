;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent-round2-test
  "Review round 2, 20261204195452-7e756fa9 (NO-SHIP on fa92c69), fix list
   steps 1 and 2.

   The record of a native prompt is not proof that a person answered: any
   process that can feed the :claude-code hook transport writes it, naming
   the session it likes. So a native record never allows a floor call by
   itself, and never tells a rule's yes hook. It allows only a call that a
   permission granted with Evidence still covers (`remember-permitted!`).

   The hook transport is reproduced in process, as the hook script reaches
   it: `ga/decide :claude-code <payload>` through a stub :claude-code
   projection registered like hive-claude's. Nothing here touches a live
   hook or the running hive. No var is redefined; the ledger is isolated."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.registry :as registry]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.consent-stub :as stub]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.host.cloak :as cloak]
            [hive-spi.guard.ports :as gp]))

(def ^:private rule-id :t/ask-memory)

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (ask/unregister-yes-hook! rule-id)
    (try (f) (finally (ask/clear-asks!) (ask/unregister-yes-hook! rule-id)))))

(def ^:private memory-ask
  [{:rule/id rule-id :rule/phases #{:pre-tool}
    :rule/match {:match/tool ["memory" "mcp__hive__memory"]}
    :rule/verdict :ask :rule/reason "memory asks"}])

(def ^:private claude-projection
  "Decodes a Claude Code PreToolUse payload the way hive-claude's projection
   does: the session is whatever session_id the payload names (blank: none)."
  (reify gp/IGuardProjection
    (harness-id [_] :claude-code)
    (decode-event [_ raw]
      (cond-> {:guard/harness :claude-code :guard/phase :pre-tool
               :tool/name (:tool_name raw) :tool/input (:tool_input raw)}
        (not (str/blank? (:session_id raw))) (assoc :session/id (:session_id raw))))
    (encode-decision [_ d] d)
    (render-config [_ _] {:files [] :notes []})))

(defn- counting-no [asks]
  (cloak/local-asker :notify (fn [_] (swap! asks inc) (r/err :consent/declined {:message "declined"}))))

(defn- with-guard [consent f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test memory-ask)]
                            :mode        :enforce
                            :ledger-path false
                            :ask         {:consent consent :on-native-ask false}})
      (registry/register! claude-projection)
      (f a)
      (finally (proto/shutdown! a)))))

(defn- hook-payload
  "What an agent pipes into the hook transport: a PreToolUse naming
   `session-id`, for the call it is about to make on the floor."
  [session-id]
  {:hook_event_name "PreToolUse" :session_id session-id
   :tool_name "mcp__hive__memory" :tool_input {"command" "query"}})

(defn- floor-call [caller-id]
  {:tool "memory" :input (cond-> {:command "query"} caller-id (assoc :_caller_id caller-id))})

;;; --- step 2: the reviewer's forgery, as a test ---------------------------------

(deftest step2-a-forged-hook-prompt-does-not-allow-the-floor-call
  (testing "an agent-chosen session_id piped into the hook transport"
    (let [asks (atom 0) told (atom [])]
      (ask/register-yes-hook! rule-id (fn [_ sessions _] (swap! told conj sessions)))
      (with-guard (counting-no asks)
        (fn [_]
          (is (= :ask (:guard/verdict (ga/decide :claude-code (hook-payload "ling-7")))))
          (let [before @asks
                d (ga/decide :mcp (floor-call "ling-7"))]
            (is (= :deny (:guard/verdict d)) "expected :deny (was :allow :harness-prompt)")
            (is (= (inc before) @asks) "expected consent asks +1")
            (is (= [] @told) "expected the yes-hook not called"))))))
  (testing "a blank session_id, and a floor call with no caller id"
    (let [asks (atom 0)]
      (with-guard (counting-no asks)
        (fn [_]
          (is (= :ask (:guard/verdict (ga/decide :claude-code (hook-payload "")))))
          (let [before @asks
                d (ga/decide :mcp (floor-call nil))]
            (is (= :deny (:guard/verdict d)) "expected :deny (was :allow)")
            (is (= (inc before) @asks))))))))

;;; --- step 2: the reviewer's forgery, as a test ---------------------------------

;;; --- step 1: a native record allows only an evidence-backed permission's call --

(def ^:private scope-ask
  {:guard/verdict :ask :guard/rule-id :guard/session-project-scope :guard/reason "outside"})

(defn- hev [sid]
  {:guard/harness :claude-code :guard/phase :pre-tool :session/id sid
   :tool/name "mcp__hive__memory" :tool/input {"command" "query" "scope" "px"}})

(defn- fev [sid]
  {:guard/harness :mcp :guard/phase :pre-tool :session/id sid
   :tool/name "memory" :tool/input {"command" "query" "scope" "px"}})

(defn- opts [consent now]
  {:consent consent :now now :projects-of (fn [_ _] #{"px"})})

(deftest step1-a-native-record-alone-allows-nothing
  (testing "a native prompt, then the identical floor call of the same session"
    (let [asks (atom 0) no (counting-no asks)]
      (is (= :ask (:guard/verdict (ask/resolve-ask scope-ask (hev "s") (opts no 0)))))
      (let [d (ask/resolve-ask scope-ask (fev "s") (opts no 1))]
        (is (= :deny (:guard/verdict d)) "expected :deny")
        (is (= 1 @asks) "expected consent asks +1"))
      (testing "and the record is spent: a second floor call asks again"
        (ask/resolve-ask scope-ask (fev "s") (opts no 2))
        (is (= 2 @asks)))))
  (ask/clear-asks!)
  (testing "a floor call covered by a permission granted with Evidence stays :allow :session"
    (let [asks (atom 0) no (counting-no asks)]
      (is (r/ok? (ask/request-permission! {:session "s" :project "px" :reason "r"}
                                          {:consent (stub/asker :test (constantly (r/ok :granted)))
                                           :clock (constantly 0)})))
      (let [d (ask/resolve-ask scope-ask (fev "s") (opts no 1))]
        (is (= :allow (:guard/verdict d)))
        (is (= :session (:guard/granted d))))
      (testing "the native handoff of a permitted call still reaches the floor"
        (is (= :session (:guard/granted (ask/resolve-ask scope-ask (hev "s") (opts no 2)))))
        (is (= :allow (:guard/verdict (ask/resolve-ask scope-ask (fev "s") (opts no 3))))))
      (testing "once the permission is revoked, that handoff allows nothing"
        (ask/resolve-ask scope-ask (hev "s") (opts no 4))
        (ask/revoke-permission! "s" "px")
        (ask/resolve-ask scope-ask (hev "s") (opts no 5))
        (is (= :deny (:guard/verdict (ask/resolve-ask scope-ask (fev "s") (opts no 6))))))
      (is (= 1 @asks) "only the call after revoke reached the operator"))))
