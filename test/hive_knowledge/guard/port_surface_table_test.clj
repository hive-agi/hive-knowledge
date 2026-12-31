;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.port-surface-table-test
  "Review N1 of PR #262 (card 20261204120550-4ea3aecb): a consent port's
   `{:ok :granted :approved-via X}` grants only when X is a usable identity
   AND the hive-notify registry reports X as a human surface. hive-knowledge
   never asserts human-surface on its own.

   The probe table runs on all three paths (waiver, permission, floor :ask).
   The registry is a stub `:surface-of` port injected through `:ask` config,
   the consent port a stub IConsent; no var is redefined, no real ask is
   sent. This namespace names no var the fix adds, so it compiles against the
   code before the fix and fails there by behaviour."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.host.cloak :as cloak]))

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

(def ^:private rules
  [{:rule/id :t/deny-sed :rule/phases #{:pre-tool} :rule/match {:match/tool ["Bash"]}
    :rule/verdict :deny :rule/reason "no sed"}
   {:rule/id :t/ask-fetch :rule/phases #{:pre-tool} :rule/match {:match/tool ["WebFetch"]}
    :rule/verdict :ask :rule/reason "fetching asks first"}])

(def registry
  "What the stub hive-notify registry declares: backend id -> human surface?"
  {:dialog true :desktop true :sound false :cli false :widget false})

(defn registry-surface
  "A `:surface-of` port over `registry`: {:human? bool :reason kw}."
  [via]
  (cond
    (not (contains? registry via)) {:human? false :reason :unknown-backend}
    (get registry via)             {:human? true}
    :else                          {:human? false :reason :not-human-surface}))

(defn absent-surface
  "A `:surface-of` port whose hive-notify is not loaded."
  [_via]
  {:human? false :reason :hive-notify-absent})

(def probes
  "The reviewer's probe list: [label approved-via surface-of grants?]."
  [[":sound (registered, not human)" :sound registry-surface false]
   [":cli (registered, not human)" :cli registry-surface false]
   [":widget (registered, not human)" :widget registry-surface false]
   [":foo (unknown)" :foo registry-surface false]
   ["the string \"true\"" "true" registry-surface false]
   ["the string \"sound\"" "sound" registry-surface false]
   ["NBSP inside" "dia\u00A0log" registry-surface false]
   ["NBSP alone" "\u00A0" registry-surface false]
   ["ZWSP inside" "dia\u200Blog" registry-surface false]
   ["over 64 chars" (apply str "d" (repeat 64 "x")) registry-surface false]
   ["blank" "   " registry-surface false]
   [":dialog with hive-notify absent" :dialog absent-surface false]
   [":dialog (registered human)" :dialog registry-surface true]
   ["\"desktop\" (registered human, as a string)" "desktop" registry-surface true]])

(defn- port [via]
  (cloak/local-asker :notify (fn [_req] {:ok :granted :approved-via via})))

(defn- run-paths
  "Each path's outcome under a port granting with `via` and registry
   `surface-of`: {:waiver granted? :permission granted? :ask granted?}."
  [via surface-of]
  (let [a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources     [(source/make-inline-source :source/test rules)]
                            :mode        :enforce
                            :ledger-path false
                            :ask         {:consent (port via) :surface-of surface-of
                                          :on-native-ask false}})
      (let [w (ga/request-waiver! {:session "s1" :rule "t/deny-sed" :minutes 5 :reason "r"})
            p (ga/request-permission! {:session "s1" :project "hive-assay" :reason "r"})
            d (ga/decide :mcp {:tool "WebFetch" :input {:url "https://example.org"} :session-id "s1"})]
        {:waiver     (contains? w :ok)
         :permission (contains? p :ok)
         :ask        (= :allow (:guard/verdict d))
         :rows       (ga/consent-asks)
         :waivers    (ga/waivers)
         :perms      (ga/permissions)})
      (finally (proto/shutdown! a)))))

(deftest only-a-registered-human-backend-grants-through-a-port
  (doseq [[label via surface-of grants?] probes]
    (testing label
      (let [{:keys [waiver permission ask waivers perms]} (run-paths via surface-of)]
        (is (= grants? waiver) "waiver")
        (is (= grants? permission) "permission")
        (is (= grants? ask) ":ask verdict")
        (when-not grants?
          (is (empty? waivers) "no waiver installed")
          (is (empty? perms) "no permission installed"))))))

(deftest a-refusal-names-the-surface-and-why
  (testing "N1: the refusal message names the surface and the reason"
    (doseq [[via surface-of why] [[:sound registry-surface "not a human surface"]
                                  [:foo registry-surface "unknown"]
                                  [:dialog absent-surface "hive-notify"]]]
      (let [{:keys [rows]} (run-paths via surface-of)]
        (is (= [:refused :refused :refused] (mapv :outcome rows)))
        (is (every? #(re-find (re-pattern (name via)) (str (:message %))) rows) (pr-str via))
        (is (every? #(re-find (re-pattern why) (str (:message %))) rows) why))))
  (testing "N2: a refusal row carries the backend whenever it is known"
    (let [{:keys [rows]} (run-paths :sound registry-surface)]
      (is (= [:sound :sound :sound] (mapv :backend rows)))))
  (testing "N2: an identity that is not one is not put in the row as a backend"
    (let [{:keys [rows]} (run-paths "dia\u200Blog" registry-surface)]
      (is (every? #(nil? (:backend %)) rows)))))

(deftest asked-by-says-where-it-came-from
  (testing "N3: waiver and permission rows: the session the agent named, marked :claimed"
    (let [{:keys [rows]} (run-paths :dialog registry-surface)
          [w p] rows]
      (is (= ["s1" :claimed] ((juxt :asked-by :asked-by-source) w)))
      (is (= ["s1" :claimed] ((juxt :asked-by :asked-by-source) p))))))
