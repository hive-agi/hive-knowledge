;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.rule-copy-drift-test
  "Fails when a repo copy of a guard-rule block drifts from the memory entry it
   copies.

   A guard rule is STATED in hive memory, and the entry is what the guard loads.
   A test that pins a rule's behaviour reads a verbatim copy of the entry's
   fenced block from `test/`, because a unit test must not depend on a live
   backend. The copy can then go stale without anyone noticing: the entry is
   edited, the copy is not, and the pinning test keeps proving the OLD rule.

   This test closes that gap. It asks the live coordinator (nREPL, port
   `HIVE_GUARD_DRIFT_PORT`, default 7910) for the rules its memory source
   loads, and compares each copy with the rules cited to its entry. Without a
   coordinator it SKIPS and says so, unless `HIVE_GUARD_DRIFT=require`, which
   turns the skip into a failure for a run that must prove the copies current.

   A new copy is one line in `copies`."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.memory-source :as memory-source]
            [nrepl.core :as nrepl]))

(def ^:private copies
  "Repo copy (a classpath resource) -> the memory entry whose block it copies."
  {"hive_knowledge/guard/regex_pattern_rules.edn" "20261017004103-0625214c"})

(def ^:private compared-keys
  [:rule/id :rule/phases :rule/match :rule/verdict :rule/reason :rule/citations])

(defn- comparable
  [rule]
  (select-keys rule compared-keys))

(defn- port
  []
  (or (some-> (System/getenv "HIVE_GUARD_DRIFT_PORT") parse-long) 7910))

(defn- required?
  []
  (= "require" (System/getenv "HIVE_GUARD_DRIFT")))

(defn- copy-rules
  "The rules the copy at `resource` parses into, read as entry `entry-id`, so
   their inherited citations match the live ones."
  [resource entry-id]
  (mapv comparable
        (memory-source/parse-rules
         {:id       entry-id
          :type     "convention"
          :tags     ["guard-rule"]
          :duration "permanent"
          :content  (str "```guard-rule\n" (slurp (io/resource resource)) "\n```\n")})))

(def ^:private live-rules-code
  (pr-str
   `(->> ((requiring-resolve 'hive-spi.guard.ports/load-rules)
          ((requiring-resolve 'hive-knowledge.guard.memory-source/make-memory-source) {}))
         (mapv #(select-keys % ~compared-keys))
         pr-str)))

(defn- live-rules
  "Every rule the live coordinator's memory source loads, or nil when no
   coordinator answers."
  []
  (try
    (with-open [conn (nrepl/connect :port (port))]
      (let [values (-> (nrepl/client conn 60000)
                       (nrepl/message {:op "eval" :code live-rules-code})
                       nrepl/response-values)]
        (some-> (last values) edn/read-string)))
    (catch java.net.ConnectException _no-coordinator nil)))

(defn- skip!
  [why]
  (if (required?)
    (is false (str "rule-copy drift could not be checked: " why))
    (println "rule-copy drift: SKIPPED," why
             "(set HIVE_GUARD_DRIFT=require to make this a failure)")))

(deftest each-repo-copy-matches-its-memory-entry
  (if-let [live (live-rules)]
    (doseq [[resource entry-id] copies]
      (testing (str resource " against " entry-id)
        (is (= (set (copy-rules resource entry-id))
               (set (filter #(some #{entry-id} (:rule/citations %)) live)))
            "the repo copy and the memory entry state different rules: copy the entry's block into the resource")))
    (skip! (str "no coordinator on nREPL port " (port)))))

(deftest one-entry-states-the-regex-guard
  (testing "the bookstore warn rules were merged into 20261017004103-0625214c, not left beside it"
    (if-let [live (live-rules)]
      (is (empty? (filter #(str/starts-with? (name (:rule/id %)) "regex-via-hive-system-") live)))
      (skip! (str "no coordinator on nREPL port " (port))))))
