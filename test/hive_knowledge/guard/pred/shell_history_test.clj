;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.shell-history-test
  "`:pred/shell-git-history`, `:pred/shell-listing-grep` and
   `:pred/carto-history-loaded`, then the two denies axiom
   20260529133309-1805d6d4 states over them, through engine/decide.

   The command that motivated them, 2026-11-26 (workspace root elided):
     cd <workspace>; ls hive-mcp-wiki | grep -i -e meas -e bench;
     ls hive-mcp-www/data; git -C hive-mcp-www log --oneline -8 --
     data/bench.json data/bench.edn src/hive_mcp_www/promote/bench.clj
   Nothing fired: the grep is fed by a pipe naming no source, and no rule
   judged a git history query at all."
  (:require [clojure.test :refer [deftest is use-fixtures]]
            [hive-guard.core.engine :as ge]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.listing-feed :as lf]
            [hive-knowledge.guard.pred.shell-search :as ss]))

(def ^:private cwd "/w")

(defn- in-ws? [dir] (boolean (re-find #"^/w(/|$)" dir)))

(def ^:private motivating
  (str "cd /w; ls hive-mcp-wiki | grep -i -e meas -e bench -e assay; ls hive-mcp-www/data; "
       "git -C hive-mcp-www log --oneline -8 -- data/bench.json data/bench.edn "
       "src/hive_mcp_www/promote/bench.clj"))

;;; --- git history -------------------------------------------------------------

(deftest git-history-queries-are-recognized
  (doseq [cmd [motivating
               "git log --oneline -- src/a.clj"
               "git log -L 10,20:src/a.clj"
               "git log -L:my-fn:src/a.clj"
               "git log -Sfoo"
               "git log -S foo"
               "git log --follow docs/x.md"
               "git log --oneline src/a.clj"
               "git -C repo log --format=%h deps.edn"
               "git log --oneline | grep fix"
               "git blame src/a.clj"
               "git blame -L 3,9 src/a.clj"
               "git show --name-only HEAD"
               "git show --stat -s abc123"
               "cd repo && git log -3 -- data/x.json | cat"]]
    (is (ss/git-history? cmd) cmd)))

(deftest other-git-is-left-alone
  (doseq [cmd ["git log --oneline -5"
               "git log -p -- src/a.clj"
               "git log --stat -- src/a.clj"
               "git log --graph --oneline"
               "git show HEAD"
               "git show HEAD:deps.edn"
               "git show --name-only HEAD:src/a.clj"
               "git status"
               "git diff -- src/a.clj"
               "git commit -m 'git log -- x.clj'"
               "echo git log -- a.clj"
               "gitk -- a.clj"]]
    (is (not (ss/git-history? cmd)) cmd)))

(deftest git-subcommand-drops-global-options
  (is (= ["log" ["--oneline"]] (ss/git-subcommand ["git" "-C" "d" "-c" "a=b" "--no-pager" "log" "--oneline"])))
  (is (= ["status" []] (ss/git-subcommand ["/usr/bin/git" "status"])))
  (is (nil? (ss/git-subcommand ["git" "-C" "d"])))
  (is (nil? (ss/git-subcommand ["ls"]))))

;;; --- filtered listings -------------------------------------------------------

(deftest listings-fed-to-a-search-inside-a-workspace
  (is (= ["/w/hive-mcp-wiki"] (lf/listing-grep-targets cwd motivating)))
  (doseq [cmd [motivating
               "ls | grep bench"
               "ls -la src | grep clj"
               "find . -name '*.clj' | grep carto"
               "tree -L 2 | grep test"
               "git ls-files | grep history"
               "fd history | rg clj"
               "cd sub && ls | grep x"]]
    (is (lf/listing-grep? cwd cmd in-ws?) cmd)))

(deftest listings-outside-a-workspace-and-plain-listings-are-allowed
  (doseq [cmd ["ls ~/.m2/repository | grep -i guard"
               "ls /var/log | grep app"
               "cd /tmp && ls | grep x"
               "ls hive-mcp-www/data"
               "ls src"
               "ps aux | grep java"
               "docker ps | grep pg"
               "grep -n x README.md"]]
    (is (not (lf/listing-grep? cwd cmd in-ws?)) cmd)))

(deftest in-workspace-dir-walks-up
  (let [tmp  (doto (java.io.File/createTempFile "wsdir" "") (.delete) (.mkdirs))
        deep (doto (java.io.File. tmp "a/b") (.mkdirs))]
    (is (false? (lf/in-workspace-dir? (str deep))))
    (spit (java.io.File. tmp ".hive-project.edn") "{}")
    (is (true? (lf/in-workspace-dir? (str deep))))
    (is (false? (lf/in-workspace-dir? nil)))))

;;; --- the rules, through the engine ------------------------------------------

(def ^:private bash-tools ["Bash" "mcp__hive__bash" "mcp__emacs__bash" "mcp__clojure-mcp__bash"])

(def ^:private history-rule
  {:rule/id      :guard/carto-first-no-shell-git-history
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool bash-tools
                  :match/input-pattern "\\bgit\\b"
                  :match/pred :pred/and
                  :match/and [{:match/pred :pred/shell-git-history}
                              {:match/pred :pred/carto-history-loaded}]}
   :rule/verdict :deny
   :rule/reason  "use carto history"})

(def ^:private listing-rule
  {:rule/id      :guard/carto-first-no-shell-listing-grep
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool bash-tools
                  :match/input-pattern "\\b(ls|find|tree|fd|fdfind|locate|ls-files|ls-tree)\\b"
                  :match/pred :pred/shell-listing-grep}
   :rule/verdict :deny
   :rule/reason  "use fs glob / project find / carto search"})

(def ^:private history-loaded? (atom true))

(use-fixtures :each
  (fn [f]
    (gm/register-builtin-preds!)
    (reset! history-loaded? true)
    (binding [lf/*in-workspace?*          in-ws?
              ss/*carto-history-loaded?*  #(deref history-loaded?)]
      (ss/register-preds!)
      (f))))

(defn- verdict [rules cmd]
  (:guard/verdict (ge/decide rules {:guard/phase :pre-tool :guard/harness :claude-code
                                    :cwd cwd :tool/name "mcp__hive__bash"
                                    :tool/input {:command cmd}})))

(deftest the-motivating-command-is-refused-twice-over
  (is (= :deny (verdict [history-rule] motivating)))
  (is (= :deny (verdict [listing-rule] motivating))))

(deftest history-deny-waits-for-carto-history
  (reset! history-loaded? false)
  (is (= :allow (verdict [history-rule] "git log -- src/a.clj")))
  (reset! history-loaded? true)
  (is (= :deny (verdict [history-rule] "git log -- src/a.clj"))))

(deftest ordinary-commands-pass-both-rules
  (doseq [cmd ["git log --oneline -5" "git status" "ls src" "ps aux | grep java"
               "ls ~/.m2/repository | grep guard" "git show HEAD"]]
    (is (= :allow (verdict [history-rule listing-rule] cmd)) cmd)))
