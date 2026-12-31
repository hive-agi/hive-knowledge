(ns hive-knowledge.guard.caller-test
  "Ledger attribution keys on the transport-stamped caller id, never on the
   model-supplied `agent_id` argument. Stubs only: an inline rule source and a
   temp-file ledger handed in through the addon's config port."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.protocol :as proto]
            [hive-knowledge.guard.addon :as ga]
            [hive-guard.core.caller :as caller]
            [hive-knowledge.guard.projection.mcp :as mcp]
            [hive-guard.core.source :as source]
            [hive-knowledge.guard.isolated-ledger :as il]))

;; ── pure resolution ─────────────────────────────────────────────────────────

(use-fixtures :each il/isolated-ledger)

(deftest the-verified-id-wins-then-the-transport-then-the-claim
  (is (= {:id "ling-7" :source :verified :claimed "coordinator"}
         (caller/resolve-caller {:verified-id "ling-7" :caller-id "ling-x"
                                 :claimed-id "coordinator"})))
  (is (= {:id "coordinator:42" :source :transport :claimed "ling-9"}
         (caller/resolve-caller {:caller-id "coordinator:42" :claimed-id "ling-9"})))
  (is (= {:id "ling-9" :source :args :claimed "ling-9"}
         (caller/resolve-caller {:claimed-id "ling-9"})))
  (is (= {:id nil :source nil}
         (caller/resolve-caller {:caller-id "  " :claimed-id ""}))))

(deftest the-transport-id-is-read-from-ctx-or-the-stamped-args
  (is (= "c:1" (caller/transport-caller-id {:caller-id "c:1" :input {:_caller_id "c:2"}})))
  (is (= "c:2" (caller/transport-caller-id {:input {:_caller_id "c:2"}})))
  (is (= "c:3" (caller/transport-caller-id {:input {"_caller_id" "c:3"}})))
  (is (nil? (caller/transport-caller-id {:input {:agent_id "x"}}))))

(deftest tags-are-added-and-the-legacy-agent-tag-is-kept
  (is (= ["agent:coordinator" "agent-session:coordinator:42"]
         (caller/attribution-tags {:id "coordinator:42" :source :transport :claimed "coordinator"})))
  (is (= ["agent:x" "agent-session:ling-7" caller/verified-tag]
         (caller/attribution-tags {:id "ling-7" :source :verified :claimed "x"})))
  (is (= ["agent:ling-9" caller/unverified-tag]
         (caller/attribution-tags {:id "ling-9" :source :args :claimed "ling-9"})))
  (is (= [] (caller/attribution-tags {:id nil :source nil}))))

;; ── the projection ──────────────────────────────────────────────────────────

(deftest a-forged-agent-id-does-not-change-who-the-event-is
  (let [e (mcp/->event {:tool "Bash" :agent-id "coordinator"
                        :input {:command "ls" :_caller_id "ling-7"}})]
    (is (= "ling-7" (:agent/id e)) "the transport's caller id, not the claim")
    (is (= :transport (:agent/id-source e)))
    (is (= "coordinator" (:agent/claimed-id e))))
  (testing "no transport stamp: the claim is used, marked as args"
    (let [e (mcp/->event {:tool "Bash" :agent-id "ling-9" :input {}})]
      (is (= "ling-9" (:agent/id e)))
      (is (= :args (:agent/id-source e)))))
  (testing "a verified caller id beats both"
    (let [e (mcp/->event {:tool "Bash" :agent-id "x" :verified-caller-id "ling-v"
                          :input {:_caller_id "ling-t"}})]
      (is (= ["ling-v" :verified] [(:agent/id e) (:agent/id-source e)])))))

;; ── the ledger, end to end through the seam ─────────────────────────────────

(def deny-bash
  {:rule/id      :guard/test-deny-bash
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool ["Bash"]}
   :rule/verdict :deny
   :rule/reason  "test"})

(defn- read-entries [p]
  (with-open [r (io/reader p)]
    (mapv edn/read-string (line-seq r))))

(defn- with-ledger* [f]
  (let [p (str (System/getProperty "java.io.tmpdir")
               "/guard-caller-test-" (System/nanoTime) ".ednl")
        a (ga/make-addon)]
    (try
      (proto/initialize! a {:sources [(source/make-inline-source :source/test [deny-bash])]
                            :mode :enforce
                            :ledger-path p})
      (f)
      (proto/shutdown! a)
      (read-entries p)
      (finally (proto/shutdown! a) (io/delete-file (io/file p) true)))))

(deftest the-ledger-attributes-a-refusal-to-the-transport-caller
  (let [[e & more] (with-ledger*
                     #(ga/decide :mcp {:tool "Bash" :agent-id "coordinator"
                                       :input {:command "rm -rf /" :_caller_id "ling-7"}}))]
    (is (nil? more))
    (is (= :guard/test-deny-bash (:rule-id e)))
    (is (= "ling-7" (:agent-id e)) "a forged agent_id cannot move the refusal")
    (is (= :transport (:agent-source e)))
    (is (= "coordinator" (:agent-claimed e)))
    (is (some #{"agent:coordinator"} (:tags e)) "the legacy role tag is kept")
    (is (some #{"agent-session:ling-7"} (:tags e)))
    (is (not-any? #{caller/unverified-tag} (:tags e)))))

(deftest the-claim-alone-is-recorded-as-unverified
  (let [[e] (with-ledger* #(ga/decide :mcp {:tool "Bash" :agent-id "ling-9"
                                            :input {:command "ls"}}))]
    (is (= "ling-9" (:agent-id e)))
    (is (= :args (:agent-source e)))
    (is (some #{caller/unverified-tag} (:tags e)))
    (is (not-any? #(str/starts-with? % "agent-session:") (:tags e)))))

(deftest ledger-entry-is-pure-and-total
  (let [e (ga/ledger-entry {:guard/rule-id :r} {:guard/harness :mcp :tool/name "Bash"} false)]
    (is (= :r (:rule-id e)))
    (is (not (contains? e :agent-id)))
    (is (not (contains? e :tags)))))
