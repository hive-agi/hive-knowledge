;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.memory-index-test
  "Teeth for tool-friction 20261103171320-4464edcb: a refused MEMORY.md edit
   names the offending line."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.engine :as engine]
            [hive-knowledge.guard.memory-index :as mi]))

(def ^:private path "/home/u/.claude/projects/-p/memory/MEMORY.md")

(def ^:private rule
  "The rule as convention 20261015170814-29ee0dd8 states it (reason abridged)."
  {:rule/id      :guard/memory-index-pointer-lines-edit
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool ["Edit"]}
   :rule/verdict :deny
   :rule/reason  "MEMORY.md is an index: every line written must be a pointer citing a hive id."})

(defn- edit [new-string]
  {:guard/phase :pre-tool :tool/name "Edit"
   :tool/input {:file_path path :old_string "x" :new_string new-string}})

(deftest offending-lines-are-numbered
  (is (= [] (mi/offending-lines "- A: hive 20261103171320-4464edcb\n\n- B: hive 20261103171320-4464edcc")))
  (is (= [[2 "partial anchor"]]
         (mi/offending-lines "- A: hive 20261103171320-4464edcb\npartial anchor"))))

(deftest the-refusal-names-the-offending-line
  (let [ev (mi/enrich (edit "- New: hive 20261103171320-4464edcb\n- old line without id"))
        reason (:guard/reason (engine/rule->decision rule ev))]
    (testing "the valid pointer is not blamed, the anchor fragment is"
      (is (str/includes? reason "line 2: \"- old line without id\""))
      (is (not (str/includes? reason "line 1:")))
      (is (str/includes? reason "anchor old_string/new_string on whole lines")))))

(deftest no-detail-elsewhere
  (is (nil? (:guard/details (mi/enrich (assoc-in (edit "prose") [:tool/input :file_path] "/tmp/x.md")))))
  (is (nil? (:guard/details (mi/enrich (edit "- ok: hive 20261103171320-4464edcb")))))
  (is (= {:x 1} (mi/enrich {:x 1}))))
