;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.carto-first-artifacts-test
  "The carto-first read rules and the `.artifacts/` run scripts.

   Friction 20261125100116-582e7e0b: a `.bb` run script under `.artifacts/` is a
   disposable script, not tracked source, yet the shell read rule and the native
   Read rule both refused reading it. The shell rule was narrowed with a negative
   lookahead on `.artifacts/`; this pins the same lookahead for the native Read
   rule, with existing predicates only, through the real engine.

   The rule maps below are the EDN the operator applies to the guard-rule block
   of axiom 20260529133309-1805d6d4; the test holds them to their examples."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.session-tools :as session-tools]))

(def source-ext "\\.(clj[csxdwr]?|cljel|cljrs|bb)")

(def not-artifacts "^(?!(.*/)?\\.artifacts/).*")

(def native-read-rule
  {:rule/id      :guard/carto-first-no-native-read-of-clojure-source
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool          ["Read" "mcp__emacs__read_file"]
                  :match/input-pattern (str source-ext "\\b")
                  :match/pred          :pred/and
                  :match/and           [{:match/pred :pred/input-kv-re
                                         :match/input-kv-re {:file_path (str not-artifacts source-ext)}}
                                        {:match/pred :pred/not
                                         :match/not  {:match/pred :pred/session-hive-tools-lost}}]}
   :rule/verdict :deny})

(def shell-read-rule
  {:rule/id      :guard/carto-first-no-shell-read-of-source
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool          ["Bash"]
                  :match/input-pattern "\\.(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig)\\b"
                  :match/pred          :pred/shell-prints-path
                  :match/reads-path    "^(?!(.*/)?\\.artifacts/).*\\.(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig)$"}
   :rule/verdict :deny})

(defn- read-ev [path] {:guard/phase :pre-tool :tool/name "Read" :tool/input {:file_path path}})
(defn- sh-ev [cmd] {:guard/phase :pre-tool :tool/name "Bash" :tool/input {:command cmd}})

(defn- engine []
  (gm/register-builtin-preds!)
  (session-tools/register-preds!))

(deftest native-read-of-tracked-source-fires
  (engine)
  (doseq [p ["/r/src/a/core.clj" "/r/src/run.bb" "/r/test/a_test.cljc"]]
    (is (gm/matches? native-read-rule (read-ev p)) p)))

(deftest native-read-of-an-artifacts-script-passes
  (engine)
  (doseq [p [".artifacts/run1/drive-r2.bb" "/r/.artifacts/x/drive-r2.bb" "/r/.artifacts/x/y/z.clj" "/r/README.md"]]
    (is (not (gm/matches? native-read-rule (read-ev p))) p)))

(deftest shell-read-keeps-the-same-split
  (engine)
  (testing "tracked source fires"
    (is (gm/matches? shell-read-rule (sh-ev "sed -n 55,80p src/a/core.clj")))
    (is (gm/matches? shell-read-rule (sh-ev "cat src/a/core.bb"))))
  (testing "an artifacts script and a doc pass"
    (is (not (gm/matches? shell-read-rule (sh-ev "cat .artifacts/run1/drive-r2.bb"))))
    (is (not (gm/matches? shell-read-rule (sh-ev "sed -n 1,20p /w/repo/.artifacts/r/x.bb"))))
    (is (not (gm/matches? shell-read-rule (sh-ev "sed -n 55,80p READINESS.md"))))))
