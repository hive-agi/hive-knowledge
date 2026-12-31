;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.consent-evidence-test
  "Friction 20261121200956-65bbd899: `project guard waiver` answered
   granted? true at once, no operator yes visible, approver unnamed.

   A waiver or a project permission is granted only on EVIDENCE that a
   consent channel put the question to the operator and got a yes: which
   channel, which surface, when it asked, when it was answered, who
   approved, and the very question it answered. Anything else refuses,
   whatever its shape, and the refusal names why: no surface could ask, the
   operator declined, nobody answered in time.

   Every operator here is a stub IConsent injected through `:ask :consent`
   (the existing seam): no test redefines a var, none reaches a real
   surface."
  (:require [cheshire.core :as json]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.guard.waiver :as w]
            [hive-knowledge.host.cloak :as cloak]
            [hive-knowledge.guard.consent :as gc]))

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

(def ^:private rules
  [{:rule/id :t/deny-sed :rule/phases #{:pre-tool} :rule/match {:match/tool ["Bash"]}
    :rule/verdict :deny :rule/reason "no sed"}])

(defn- evidence
  "What a channel that DID put `req` to a person, and got Allow, reports."
  [req]
  {:consent/channel         :test
   :consent/surface         :stub-dialog
   :consent/approver        "pedro@stub-dialog"
   :consent/answer          :allow
   :consent/human-surface?  true
   :consent/asked-at        (System/currentTimeMillis)
   :consent/answered-at     (System/currentTimeMillis)
   :consent/request         req})

(defn- recording
  "A stub channel: records every question it is handed, answers `answer-fn`."
  [asked answer-fn]
  (cloak/local-asker :test (fn [req] (swap! asked conj req) (answer-fn req))))

(defn- with-addon [consent f]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test rules)]
                            :mode        :enforce
                            :ledger-path false
                            :ask         {:consent consent}})
      (f a)
      (finally (proto/shutdown! a)))))

(defn- tool-call [a params]
  (let [res ((:handler (first (proto/tools a))) params)]
    (assoc (json/parse-string (get-in res [:content 0 :text]) true) ::error? (:isError res))))

(def ^:private waiver-ask
  {"command" "waiver" "session" "s1" "rule" "t/deny-sed" "minutes" 5 "reason" "generated file"})

(def ^:private permission-ask
  {"command" "permission" "session" "s1" "project" "hive-assay" "reason" "work on assay"})

(defn- bash [sid] {:tool "Bash" :input {:command "sed -i s/a/b/ f"} :session-id sid})

;;; --- the old success shape grants nothing -----------------------------------

(deftest a-bare-ok-that-never-asked-grants-no-waiver
  (doseq [[label answer] [["(r/ok :granted)" (r/ok :granted)]
                          ["(r/ok true)"     (r/ok true)]
                          ["{:ok nil}"       {:ok nil}]]]
    (testing label
      (with-addon (cloak/local-asker :test (constantly answer))
        (fn [a]
          (let [out (tool-call a waiver-ask)]
            (is (false? (:granted? out)) "no evidence that anyone was asked: refused")
            (is (= "no-evidence" (:reason out)))
            (is (true? (::error? out))))
          (is (empty? (ga/waivers)) "and nothing is installed")
          (is (= :deny (:guard/verdict (ga/decide :mcp (bash "s1"))))))))))

(deftest a-bare-ok-that-never-asked-grants-no-permission
  (with-addon (cloak/local-asker :test (constantly (r/ok :granted)))
    (fn [a]
      (let [out (tool-call a permission-ask)]
        (is (false? (:granted? out)))
        (is (= "no-evidence" (:reason out))))
      (is (empty? (ga/permissions))))))

(deftest evidence-for-another-question-grants-nothing
  (testing "a yes the channel recorded for a different question is not this yes"
    (let [asked (atom [])]
      (with-addon (recording asked (fn [req] (r/ok (evidence (assoc req :rule-id "t/other")))))
        (fn [a]
          (is (false? (:granted? (tool-call a waiver-ask))))
          (is (empty? (ga/waivers))))))))

(deftest evidence-that-is-not-from-a-person-grants-nothing
  (doseq [[label tweak] [["no human surface"  #(assoc % :consent/human-surface? false)]
                         ["answer was deny"   #(assoc % :consent/answer :deny)]
                         ["answered before asked" #(assoc % :consent/answered-at (dec (:consent/asked-at %)))]
                         ["no approver"       #(dissoc % :consent/approver)]
                         ["another channel"   #(assoc % :consent/channel :notify)]]]
    (testing label
      (with-addon (cloak/local-asker :test (fn [req] (r/ok (tweak (evidence req)))))
        (fn [a]
          (is (false? (:granted? (tool-call a waiver-ask))))
          (is (empty? (ga/waivers))))))))

;;; --- the yes: asked, answered, named -----------------------------------------

(deftest the-operators-yes-reaches-the-channel-and-is-named
  (let [asked (atom [])]
    (with-addon (recording asked (fn [req] (r/ok (evidence req))))
      (fn [a]
        (let [out (tool-call a waiver-ask)]
          (is (= 1 (count @asked)) "the question reached the channel, once")
          (is (= :guard-ask (:kind (first @asked))))
          (is (= "t/deny-sed" (:rule-id (first @asked))))
          (is (true? (:granted? out)))
          (is (= "pedro@stub-dialog" (:approver out)) "the answer names the approver")
          (is (= "test" (:channel out)) "and the channel")
          (is (= "stub-dialog" (:surface out)) "and the surface that asked")
          (is (pos-int? (:asked-at out)))
          (is (<= (:asked-at out) (:answered-at out))))
        (let [stored (first (ga/waivers))]
          (is (= "pedro@stub-dialog" (:waiver/granted-by stored)))
          (is (= :test (get-in stored [:waiver/consent :consent/channel])) "the stored waiver carries its evidence"))
        (is (= :allow (:guard/verdict (ga/decide :mcp (bash "s1")))))))))

(deftest the-operators-yes-grants-a-permission-and-is-named
  (let [asked (atom [])]
    (with-addon (recording asked (fn [req] (r/ok (evidence req))))
      (fn [a]
        (let [out (tool-call a permission-ask)]
          (is (= 1 (count @asked)))
          (is (true? (:granted? out)))
          (is (= "pedro@stub-dialog" (:approver out)))
          (is (= "test" (:channel out)))
          (is (= "stub-dialog" (:surface out))))
        (is (= "pedro@stub-dialog" (:granted-by (first (ga/permissions)))))))))

;;; --- three refusals, three names ---------------------------------------------

(def ^:private refusals
  "What a channel answers, and the reason the agent must read back."
  [["no surface could ask" (r/err :consent/no-surface {:message "no surface could ask"}) "no-surface"]
   ["the operator declined" (r/err :consent/declined {:message "declined"}) "declined"]
   ["nobody answered in time" (r/err :consent/timeout {:message "no answer"}) "timeout"]
   ;; hive-cloak's NotifyConsent says all three as :seal/denied, told apart only
   ;; by its message (hive-cloak consent.clj, NotifyConsent ask!).
   ["cloak: no notification surface"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: no notification surface can ask"})
    "no-surface"]
   ["cloak: declined"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: declined"})
    "declined"]
   ["cloak: no answer"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: no answer"})
    "timeout"]
   ;; hive-cloak since b1ce168 (2026-12-07) names the surface after the
   ;; outcome (hive-cloak consent.clj, notify-verdict).
   ["cloak: declined, naming the surface"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: declined via dialog"})
    "declined"]
   ["cloak: no answer, naming the surfaces asked"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: no answer from dialog, desktop"})
    "timeout"]
   ["cloak: no channel configured"
    (r/err :seal/denied {:message "the operator did not allow running a guard waiver past guard t/deny-sed: no consent channel is configured"})
    "no-surface"]])

(deftest no-surface-declined-and-timeout-are-told-apart
  (doseq [[label answer reason] refusals
          [kind ask] [["waiver" waiver-ask] ["permission" permission-ask]]]
    (testing (str kind ": " label)
      (let [asked (atom [])]
        (with-addon (recording asked (constantly answer))
          (fn [a]
            (let [out (tool-call a ask)]
              (is (= 1 (count @asked)))
              (is (false? (:granted? out)))
              (is (= reason (:reason out))))
            (is (empty? (ga/waivers)))
            (is (empty? (ga/permissions)))))))))

;;; --- the stored waiver validates the evidence ---------------------------------

(deftest a-waiver-without-evidence-cannot-be-stored
  (let [req {:session-id "s1" :rule :t/x}]
    (testing "the old literal is no longer enough"
      (is (r/err? (w/grant w/empty-store (assoc req :granted-by :human) 0))))
    (testing "evidence that validates is"
      (let [ev  (evidence {:kind :guard-ask})
            res (w/grant w/empty-store (assoc req :consent ev) 0)]
        (is (r/ok? res))
        (is (= ev (get-in res [:ok ["s1" :t/x] :waiver/consent])))))
    (testing "evidence that does not validate is refused"
      (is (r/err? (w/grant w/empty-store (assoc req :consent (dissoc (evidence {}) :consent/asked-at)) 0)))
      (is (r/err? (w/grant w/empty-store (assoc req :consent (assoc (evidence {}) :consent/human-surface? false)) 0))))))

;;; --- the production notify asker, over a stub ask-first (no real surface) ----

(def ^:private guard-q
  {:kind :guard-ask :tool "a guard waiver" :call "for session s1: rule t/x stops refusing for 5 min"
   :rule-id "t/x" :reason "r"})

(defn- notify-with [answer]
  (let [clock (atom 100)
        seen  (atom [])]
    [(gc/notify-asker {:ask-first (constantly (fn [q] (swap! seen conj q) (swap! clock + 50) answer))
                       :clock #(deref clock) :user "pedro"})
     seen
     #(deref clock)]))

(deftest the-notify-asker-reports-who-where-and-when
  (testing "Allow from a human surface: evidence naming the surface and the account"
    (let [[asker seen clock] (notify-with {:answer :allow :backend :dialog :asked [:dialog] :human-surface? true})
          res (gc/ask! asker guard-q clock)]
      (is (= 1 (count @seen)) "the question was handed to hive-notify")
      (is (= [[:allow "Allow"] [:deny "Deny"]] (:choices (first @seen))))
      (is (r/ok? res))
      (is (= {:consent/channel :notify :consent/surface :dialog :consent/approver "pedro@dialog"
              :consent/answer :allow :consent/human-surface? true :consent/asked-at 100
              :consent/answered-at 150 :consent/request guard-q}
             (:ok res)))))
  (doseq [[label answer reason]
          [["Allow from a surface that is not a person" {:answer :allow :backend :bot :asked [:bot] :human-surface? false} :no-evidence]
           ["Deny" {:answer :deny :backend :dialog :asked [:dialog] :human-surface? true} :declined]
           ["asked, nobody answered" {:answer nil :backend nil :asked [:dialog :desktop] :human-surface? false} :timeout]
           ["nothing could ask" {:answer nil :backend nil :asked [] :human-surface? false} :no-surface]]]
    (testing label
      (let [[asker _ clock] (notify-with answer)
            res (gc/ask! asker guard-q clock)]
        (is (r/err? res))
        (is (= reason (:reason res))))))
  (testing "hive-notify absent: no surface"
    (is (= :no-surface (:reason (gc/ask! (gc/notify-asker {:ask-first (constantly nil)}) guard-q)))))
  (testing "an unknown channel refuses"
    (is (r/err? (gc/ask! (gc/asker-for "nope") guard-q)))))
