;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.friction.user-tags-test
  "RUN-LEDGER-7: memory command=friction accepts caller tags. They are
   stored next to the contract tags, are not part of the identity, are added
   by a repeat sighting, and can never forge or replace a contract tag
   family (friction-*, tool:, tool-cmd:, scope:project:, agent:)."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.friction.addon :as addon]
            [hive-knowledge.friction.core :as fc]
            [hive-knowledge.friction.schema :as s]
            [malli.core :as m]))

(def report
  {:tool "memory" :command "friction" :kind :bug :cost :detour
   :observed "batch said success" :origin :explicit :agent-id "coordinator"})

(deftest params-accept-tags
  (testing "a vector of tags"
    (is (= ["agentic-run-ledger" "pilot"]
           (:tags (addon/params->report {:target_tool "memory" :kind "bug" :observed "x"
                                         :tags ["agentic-run-ledger" " pilot " ""]})))))
  (testing "a comma-separated string"
    (is (= ["a" "b"]
           (:tags (addon/params->report {:target_tool "memory" :kind "bug" :observed "x"
                                         :tags "a, b"})))))
  (testing "no tags: no :tags key"
    (is (not (contains? (addon/params->report {:target_tool "memory" :kind "bug" :observed "x"})
                        :tags))))
  (testing "the friction command advertises a tags param"
    (is (contains? (get-in addon/commands ["friction" :params]) "tags"))))

(deftest report-with-tags-is-valid
  (is (m/validate s/FrictionReport (assoc report :tags ["agentic-run-ledger"]))))

(deftest tags-are-stored-but-not-identity
  (let [tagged (assoc report :tags ["agentic-run-ledger"])
        tags   (fc/report->tags tagged)]
    (is (some #{"agentic-run-ledger"} tags))
    (is (= (fc/fingerprint report) (fc/fingerprint tagged))
        "a tag is a label, not a different friction")
    (is (= (count (distinct tags)) (count tags)) "no duplicates")))

(deftest tags-cannot-forge-contract-families
  (let [tags (fc/report->tags (assoc report :tags ["friction-status:fixed" "friction-count:9"
                                                   "scope:project:other" "tool:git"
                                                   "agent:mallory" "tool-friction" "ok-tag"]))]
    (is (= ["friction-status:open"] (filter #(.startsWith ^String % "friction-status:") tags)))
    (is (= ["friction-count:1"] (filter #(.startsWith ^String % "friction-count:") tags)))
    (is (= ["scope:project:hive-mcp"] (filter #(.startsWith ^String % "scope:project:") tags)))
    (is (= ["tool:memory"] (filter #(.startsWith ^String % "tool:") tags)))
    (is (some #{"ok-tag"} tags))
    (is (= 1 (count (filter #{"tool-friction"} tags))))))

(deftest a-sighting-adds-new-tags
  (let [stored (fc/report->tags (assoc report :tags ["a"]))
        merged (fc/merge-sighting stored (assoc report :tags ["a" "b" "friction-status:fixed"]))]
    (is (= 1 (count (filter #{"a"} merged))))
    (is (some #{"b"} merged))
    (is (some #{"friction-status:open"} merged))
    (is (not (some #{"friction-status:fixed"} merged)))))
