;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.approved-via-test
  "Acceptance of card WAIVER-CONSENT-3 (20261204120550-4ea3aecb): the waiver,
   the permission and the floor :ask verdict grant only on the consent port's
   `{:ok :granted :approved-via <backend>}` (WAIVER-CONSENT-2's contract),
   store and return that backend, and every ask, granted or refused, is a row
   of the consent ledger.

   The consent port is a stub IConsent (hive-knowledge.host.cloak/local-asker)
   answering a fixed value, injected through `:ask :consent`; nothing here
   redefines a var, and no real ask is sent."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [cheshire.core :as json]
            [hive-addon.protocol :as proto]
            [hive-dsl.result :as r]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.addon :as ga]
            [hive-knowledge.guard.ask :as ask]
            [hive-knowledge.guard.consent :as consent]
            [hive-knowledge.guard.consent-ledger :as cl]
            [hive-knowledge.guard.isolated-ledger :as il]
            [hive-knowledge.host.cloak :as cloak]))

(use-fixtures :each il/isolated-ledger
  (fn [f] (ask/clear-asks!) (try (f) (finally (ask/clear-asks!)))))

(def ^:private rules
  [{:rule/id :t/deny-sed :rule/phases #{:pre-tool} :rule/match {:match/tool ["Bash"]}
    :rule/verdict :deny :rule/reason "no sed"}
   {:rule/id :t/ask-curl :rule/phases #{:pre-tool} :rule/match {:match/tool ["WebFetch"]}
    :rule/verdict :ask :rule/reason "fetching asks first"}])

(defn- human-registry
  "A stub hive-notify registry (`:surface-of` port) declaring :dialog,
   :desktop and :ntfy human surfaces, nothing else."
  [via]
  (if (contains? #{:dialog :desktop :ntfy} via)
    {:human? true}
    {:human? false :reason :unknown-backend}))

(defn- port
  "A stub consent port on channel :notify answering `answer` to every
   request, counting the requests in `asked`."
  [asked answer]
  (cloak/local-asker :notify (fn [_req] (swap! asked inc) answer)))

(defn- with-addon
  ([consent f] (with-addon consent false f))
  ([consent ledger-path f]
   (let [a (ga/make-addon)]
     (try
       (proto/initialize! a {:sources     [(source/make-inline-source :source/test rules)]
                             :mode        :enforce
                             :ledger-path ledger-path
                             :ask         {:consent consent :on-native-ask false
                                           :surface-of human-registry}})
       (f a)
       (finally (proto/shutdown! a))))))

(defn- tool-call [a params]
  (let [res ((:handler (first (proto/tools a))) params)]
    (json/parse-string (get-in res [:content 0 :text]) true)))

(defn- fetch [sid] {:tool "WebFetch" :input {:url "https://example.org"} :session-id sid})

(def ^:private waiver-params {:session "s1" :rule "t/deny-sed" :minutes 5 :reason "generated file"})
(def ^:private permission-params {:session "s1" :project "hive-assay" :reason "read its tests"})

(defn- three-paths
  "What each path answers under a port answering `answer`:
   {:waiver res :permission res :ask decision :asked n}."
  [answer]
  (let [asked (atom 0)]
    (with-addon (port asked answer)
      (fn [_]
        {:waiver     (ga/request-waiver! waiver-params)
         :waivers    (ga/waivers)
         :permission (ga/request-permission! permission-params)
         :permissions (ga/permissions)
         :ask        (ga/decide :mcp (fetch "s1"))
         :rows       (ga/consent-asks)
         :asked      @asked}))))

(deftest an-ok-other-than-granted-is-refused-on-every-path
  (doseq [answer [(r/ok :yes) (r/ok true) (r/ok :allow) (r/ok {:approved-via :dialog})]]
    (testing (pr-str answer)
      (let [{:keys [waiver waivers permission permissions ask asked]} (three-paths answer)]
        (is (= 3 asked) "each path asked the port")
        (is (= :guard/waiver-refused (:error waiver)))
        (is (empty? waivers))
        (is (= :guard/permission-refused (:error permission)))
        (is (empty? permissions))
        (is (= :deny (:guard/verdict ask)))
        (is (nil? (:guard/approved-via ask)))))))

(deftest granted-without-approved-via-is-refused-on-every-path
  (doseq [answer [(r/ok :granted) {:ok :granted :approved-via nil} {:ok :granted :approved-via ""}]]
    (testing (pr-str answer)
      (let [{:keys [waiver waivers permission permissions ask rows]} (three-paths answer)]
        (is (= :guard/waiver-refused (:error waiver)))
        (is (= :no-evidence (:reason waiver)))
        (is (empty? waivers))
        (is (= :guard/permission-refused (:error permission)))
        (is (= :no-evidence (:reason permission)))
        (is (empty? permissions))
        (is (= :deny (:guard/verdict ask)))
        (is (= [:refused :refused :refused] (mapv :outcome rows)))))))

(deftest a-grant-returns-and-stores-the-approver
  (let [{:keys [waiver waivers permission permissions ask asked]}
        (three-paths {:ok :granted :approved-via :dialog})]
    (is (= 3 asked))
    (testing "waiver: stored on the waiver"
      (is (= :dialog (:waiver/approved-via (:ok waiver))))
      (is (= [:dialog] (mapv :waiver/approved-via waivers)))
      (is (str/ends-with? (:waiver/granted-by (first waivers)) "@dialog")))
    (testing "permission: stored on the permission"
      (is (= :dialog (:approved-via (:ok permission))))
      (is (= [:dialog] (mapv :approved-via permissions))))
    (testing ":ask verdict: the decision names it"
      (is (= :allow (:guard/verdict ask)))
      (is (= :dialog (:guard/approved-via ask)))
      (is (= :dialog (consent/approved-via (:guard/consent ask))))))
  (testing "the tool answers return it"
    (let [asked (atom 0)]
      (with-addon (port asked {:ok :granted :approved-via :ntfy})
        (fn [a]
          (let [w (tool-call a {"command" "waiver" "session" "s2" "rule" "t/deny-sed"
                                "minutes" 5 "reason" "r"})
                p (tool-call a {"command" "permission" "session" "s2" "project" "hive-cloak"
                                "reason" "r"})]
            (is (true? (:granted? w)))
            (is (= "ntfy" (:approved-via w)))
            (is (true? (:granted? p)))
            (is (= "ntfy" (:approved-via p)))))))))

(deftest every-grant-and-every-refusal-is-a-ledger-row
  (testing "a grant on each path"
    (let [{:keys [rows]} (three-paths {:ok :granted :approved-via :dialog})]
      (is (= [:waiver :permission :ask] (mapv :kind rows)))
      (is (every? #(= :granted (:outcome %)) rows))
      (is (every? #(= :dialog (:backend %)) rows))
      (is (every? #(= "s1" (:asked-by %)) rows))
      (is (every? #(nat-int? (:answer-ms %)) rows))
      (is (= {:session "s1" :rule "t/deny-sed" :minutes 5 :reason "generated file"}
             (select-keys (first rows) [:session :rule :minutes :reason])))
      (is (= {:session "s1" :project "hive-assay"} (select-keys (second rows) [:session :project])))
      (is (= "t/ask-curl" (:rule (nth rows 2))))))
  (testing "a refusal on each path"
    (let [{:keys [rows]} (three-paths (r/err :seal/denied {:message "the operator did not allow it: declined"}))]
      (is (= [:waiver :permission :ask] (mapv :kind rows)))
      (is (every? #(= :refused (:outcome %)) rows))
      (is (every? #(nil? (:backend %)) rows))
      (is (every? #(= :declined (:refusal %)) rows))))
  (testing "rows reach the file beside the guard ledger"
    (let [dir  (str (System/getProperty "java.io.tmpdir") "/consent-ledger-test-" (System/nanoTime))
          path (str dir "/guard-ledger.ednl")
          cpath (cl/path-for path)]
      (try
        (with-addon (port (atom 0) {:ok :granted :approved-via :dialog}) path
          (fn [_]
            (ga/request-waiver! waiver-params)))
        (with-addon (port (atom 0) (r/err :seal/denied {:message "no answer"})) path
          (fn [_]
            (ga/request-waiver! waiver-params)))
        (let [lines (mapv edn/read-string (str/split-lines (slurp cpath)))]
          (is (= [[:waiver :granted :dialog] [:waiver :refused nil]]
                 (mapv (juxt :kind :outcome :backend) lines))))
        (finally
          (doseq [f (reverse (file-seq (io/file dir)))] (io/delete-file f true)))))))

(deftest port-answer-reads-the-step-2-contract
  (let [req {:kind :guard-ask :tool "t" :call "c" :rule-id "r" :reason "why"}]
    (is (= {:consent/channel :notify :consent/surface :dialog :consent/approved-via :dialog
            :consent/approver "u@dialog" :consent/answer :allow :consent/human-surface? true
            :consent/asked-at 1 :consent/answered-at 2 :consent/request req}
           (:ok (consent/port-answer :notify req {:ok :granted :approved-via :dialog} 1 2 "u" human-registry))))
    (is (= :consent/no-evidence (:error (consent/port-answer :notify req (r/ok :granted) 1 2 "u" human-registry))))
    (is (= (r/ok :yes) (consent/port-answer :notify req (r/ok :yes) 1 2 "u" human-registry)) "passed on for evidence-for")
    (is (= :no-evidence (:reason (consent/evidence-for :notify req (r/ok :yes)))))
    (is (consent/valid-evidence?
         (:ok (consent/port-answer :notify req {:ok :granted :approved-via "desktop"} 1 2 "u" human-registry))))))

(deftest a-throwing-recorder-changes-no-answer
  (let [res (cl/ask! (fn [_] (throw (AssertionError. "disk full")))
                     (port (atom 0) {:ok :granted :approved-via :dialog})
                     {:kind :guard-ask :tool "t" :call "c" :rule-id "r" :reason "why"}
                     {:kind :ask}
                     human-registry)]
    (is (= :dialog (consent/approved-via (:ok res))))))
