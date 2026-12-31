;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.regex-pattern-rules-test
  "The regex-via-hive-system.pattern guard, pinned.

   The rules are STATED in hive memory convention 20261017004103-0625214c; that
   entry is what the guard loads and enforces. `regex_pattern_rules.edn` beside
   this file is a verbatim copy of its fenced guard-rule block, so this test
   proves the block parses through the same path the memory source uses and
   decides each case as the convention says. Change both together."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as match]
            [hive-knowledge.guard.memory-source :as memory-source]))

(def ^:private rules
  (memory-source/parse-rules
   {:id       "20261017004103-0625214c"
    :type     "convention"
    :tags     ["guard-rule"]
    :duration "permanent"
    :content  (str "# regex via hive-system.pattern\n\n```guard-rule\n"
                   (slurp (io/resource "hive_knowledge/guard/regex_pattern_rules.edn"))
                   "\n```\n")}))

(defn- verdict
  [tool input]
  (let [event {:guard/phase :pre-tool :tool/name tool :tool/input input}]
    (or (some #(when (match/matches? % event) (:rule/verdict %)) rules)
        :allow)))

(def ^:private src "/w/repo/src/x/core.clj")

(deftest the-block-parses-into-four-valid-rules
  (is (= [:guard/regex-via-pattern-no-literal-in-new-source
          :guard/regex-via-pattern-no-literal-in-native-write
          :guard/regex-via-pattern-edit-with-literal
          :guard/regex-via-pattern-native-edit-with-literal]
         (mapv :rule/id rules))))

(deftest a-new-source-with-a-literal-or-raw-call-is-denied
  (is (= :deny (verdict "mcp__hive__code" {:command "carto create-file" :path src
                                           :content "(ns x)\n(def r #\"a+\")"})))
  (is (= :deny (verdict "mcp__hive__code" {:command "carto create-file" :path src
                                           :content "(defn f [s] (re-find (re-pattern \"a\") s))"})))
  (is (= :deny (verdict "Write" {:file_path src :content "(def r #\"a\")"}))))

(deftest an-edit-carrying-a-literal-only-warns
  (is (= :warn (verdict "mcp__hive__code" {:command "carto write-form" :qn "x/f"
                                           :new-body "(defn f [s] (re-find #\"a\" s))"}))))

(deftest a-native-edit-judges-only-its-new-text
  (testing "a literal or a raw call in new_string warns"
    (is (= :warn (verdict "Edit" {:file_path src :old_string "x"
                                  :new_string "(def r #\"a\")"})))
    (is (= :warn (verdict "Edit" {:file_path src :old_string "x"
                                  :new_string "(re-seq (p) s)"}))))
  (testing "removing a literal, an exempt one, a test path or a non-Clojure file passes"
    (is (= :allow (verdict "Edit" {:file_path src :old_string "(def r #\"a\")"
                                   :new_string "(def r :x/a)"})))
    (is (= :allow (verdict "Edit" {:file_path src :old_string "x"
                                   :new_string ";; pattern-exempt: java api\n(def r #\"a\")"})))
    (is (= :allow (verdict "Edit" {:file_path "/w/repo/test/x/core_test.clj" :old_string "x"
                                   :new_string "(def r #\"a\")"})))
    (is (= :allow (verdict "Edit" {:file_path "/w/repo/notes.md" :old_string "x"
                                   :new_string "(def r #\"a\")"})))))

(deftest what-the-convention-exempts-passes
  (testing "code through hive-system.pattern"
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file" :path src
                                              :content "(defn f [s] (p/scan :x/a s))"})))
    (is (= :allow (verdict "mcp__hive__code" {:command "carto write-form" :qn "x/f"
                                              :new-body "(defn f [s] (p/scan :x/a s))"}))))
  (testing "tests and hive-system's own pattern subsystem"
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file"
                                              :path "/w/repo/test/x/core_test.clj"
                                              :content "(def r #\"a+\")"})))
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file"
                                              :path "/w/hive-system/src/hive_system/pattern/foo.clj"
                                              :content "(def r #\"a+\")"}))))
  (testing "a stated exemption"
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file" :path src
                                              :content ";; pattern-exempt: a Java API wants a Pattern\n(def r #\"a+\")"}))))
  (testing "not Clojure, not a write, or only a name that starts with re-"
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file" :path "/w/repo/README.md"
                                              :content "use #\"a\""})))
    (is (= :allow (verdict "Write" {:file_path "/w/repo/notes.md" :content "(def r #\"a\")"})))
    (is (= :allow (verdict "mcp__hive__code" {:command "carto create-file" :path src
                                              :content "(defn g [] (re-frame/dispatch))"})))
    (is (= :allow (verdict "mcp__hive__code" {:command "carto read-file" :file src})))
    (is (= :allow (verdict "mcp__hive__code" {:command "carto search" :query "#\"a\""})))))
