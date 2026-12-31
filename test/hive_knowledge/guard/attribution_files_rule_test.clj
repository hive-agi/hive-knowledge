;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.attribution-files-rule-test
  "`:guard/no-ai-attribution-in-files` judges only a file written to become a
   commit message or a PR body, through `:pred/ai-attribution-pattern`. A
   brief that names the forbidden trailer as a rule is not such a file."
  (:require [clojure.test :refer [deftest is are testing]]
            [hive-knowledge.guard.attribution-scope :as scope]))

(def ^:private trailer (str "Co-Authored" "-By: Claude <noreply@anthropic" ".com>"))

(def ^:private spec {:match/message-pattern scope/axiom-pattern})

(defn- write [p] {:tool/name "Write" :tool/input {:file_path p :content (str "Rule: never add a `" trailer "` trailer.\n")}})

(def ^:private pred (scope/make-pattern-pred {:read-file (constantly nil)}))

(deftest a-brief-naming-the-trailer-is-not-a-draft
  (testing "trifecta: plain files pass"
    (are [p] (false? (pred (write p) spec))
      "/home/u/.claude/jobs/ae7bd5c4/tmp/brief.md"
      "/repo/README.md"
      "/repo/docs/conventions.md")))

(deftest a-draft-carrying-the-trailer-still-refuses
  (testing "teeth: commit and PR drafts are judged"
    (are [p] (true? (pred (write p) spec))
      "/job/tmp/pr-body.md"
      "/job/tmp/msg.txt"
      "/job/tmp/commit-msg.txt"
      "/repo/.git/COMMIT_EDITMSG")))
