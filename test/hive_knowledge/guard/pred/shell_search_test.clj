;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.shell-search-test
  "`:pred/shell-code-search` and `:pred/carto-unavailable`, then the proposed
   carto-first shell-search warning beside the axiom's current one and its
   denies, through engine/decide."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-guard.core.engine :as ge]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.shell-search :as ss]))

(def ^:private cwd "/w/repo")

(defn- ev
  ([cmd] (ev "mcp__hive__bash" cmd))
  ([tool cmd]
   {:guard/phase :pre-tool :guard/harness :claude-code :cwd cwd
    :tool/name tool :tool/input {:command cmd}}))

(deftest a-search-that-only-filters-a-programs-output-is-a-pipe-filter
  ;; an earlier bug report: `docker ps | rg` reads no source.
  (testing "pipe filters of program output"
    (doseq [c ["docker ps --format '{{.Names}} {{.Image}}' | rg -i '(fun|dc-|keycloak)'"
               "kubectl get pods | grep -i web"
               "docker ps | rg x | head -3"]]
      (is (true? (ss/pipe-filter-only? c)) c)))
  (testing "a search of files, of a source producer, or in no pipe is not"
    (doseq [c ["rg -rn foo src"
               "cat a.clj | rg foo"
               "docker ps | rg x; rg -rn foo src"
               "echo hi"
               nil]]
      (is (false? (ss/pipe-filter-only? c)) (str c)))))

(def ^:private bash-tools ["Bash" "mcp__hive__bash" "mcp__emacs__bash"])

(def ^:private current-warn
  "The rule as axiom 20260529133309-1805d6d4 states it today."
  {:rule/id      :guard/carto-first-shell-search
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool bash-tools
                  :match/input-pattern "\\b(grep|rg|ag|find)\\b"
                  :match/pred :pred/argv-head
                  :match/argv-head "grep"}
   :rule/verdict :warn
   :rule/reason  "prefer carto"
   :rule/citations ["20260529133309-1805d6d4"]})

(def ^:private proposed-warn
  (assoc current-warn :rule/match
         {:match/tool bash-tools
          :match/input-pattern "\\b(grep|egrep|fgrep)\\b"
          :match/pred :pred/and
          :match/and [{:match/pred :pred/shell-code-search}
                      {:match/pred :pred/not
                       :match/not {:match/pred :pred/carto-unavailable}}]}))

(def ^:private read-deny
  {:rule/id      :guard/carto-first-no-shell-read-of-source
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool bash-tools
                  :match/input-pattern "\\.(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig)\\b"
                  :match/pred :pred/shell-prints-path
                  :match/reads-path "\\.(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig)$"}
   :rule/verdict :deny
   :rule/reason  "read through carto"
   :rule/citations ["20260529133309-1805d6d4"]})

(def ^:private write-deny
  {:rule/id      :guard/carto-first-no-shell-write-to-source
   :rule/phases  #{:pre-tool}
   :rule/match   {:match/tool bash-tools
                  :match/input-pattern "\\.(clj[csx]?|cljel)\\b"
                  :match/pred :pred/shell-writes-path
                  :match/writes-path "\\.(clj[csx]?|cljel)$"}
   :rule/verdict :deny
   :rule/reason  "write through carto"
   :rule/citations ["20260529133309-1805d6d4"]})

(def ^:private carto-open? (atom false))

(use-fixtures :each
  (fn [f]
    (gm/register-builtin-preds!)
    (gm/register-pred! :pred/shell-code-search ss/pred-shell-code-search)
    (gm/register-pred! :pred/carto-unavailable
                       (ss/make-carto-unavailable-pred
                        #(when @carto-open? {:state :open})))
    (reset! carto-open? false)
    (try (f) (finally (ss/register-preds!)))))

(defn- verdict [rules cmd] (:guard/verdict (ge/decide rules (ev cmd))))

;;; --- the before/after table -------------------------------------------------

(def ^:private table
  "[command current proposed]"
  [["ssh -G host | grep -E '^(hostname|port)'"        :warn  :allow]
   ["git show HEAD:deps.edn | grep hive-guard"        :warn  :allow]
   ["docker ps | grep postgres"                       :warn  :allow]
   ["ls ~/.m2/repository | grep -i guard"             :warn  :allow]
   ["journalctl -u x | grep ERROR"                    :warn  :allow]
   ["ps aux | grep -v grep | grep java"               :warn  :allow]
   ["git diff | grep '^+'"                            :warn  :allow]
   ["cat README.md | grep install"                    :warn  :allow]
   ["grep ERROR /var/log/app.log"                     :warn  :allow]
   ["grep -n x docker-compose.yml"                    :warn  :allow]
   ["grep -rn foo docs/*.md"                          :warn  :allow]
   ["grep -e x notes.md"                              :warn  :allow]
   ["git log --oneline -5"                            :allow :allow]
   ["curl -s http://localhost:8080/health"            :allow :allow]
   ["docker ps"                                       :allow :allow]
   ["free -h"                                         :allow :allow]
   ["grep -rn defn src"                               :warn  :warn]
   ["grep -rn x src/"                                 :warn  :warn]
   ["grep -n defn src/a.clj"                          :warn  :warn]
   ["grep -n x README.md src/a.clj"                   :warn  :warn]
   ["grep -rn --include=*.clj x ."                    :warn  :warn]
   ["cat src/a.clj | grep defn"                       :warn  :warn]
   ["grep -c x < /tmp/out.txt"                        :warn  :warn]
   ["grep -n x $f"                                    :warn  :warn]
   ["grep x"                                          :warn  :warn]
   ["cd src && grep -rn defn ."                       :warn  :warn]
   ["bash -c 'grep -r x src'"                         :warn  :warn]])

(deftest the-current-rule-warns-on-filters-and-the-proposed-one-does-not
  (doseq [[cmd before after] table]
    (testing cmd
      (is (= before (verdict [current-warn] cmd)) "current axiom rule")
      (is (= after (verdict [proposed-warn] cmd)) "proposed rule"))))

;;; --- quiet while carto is unavailable ---------------------------------------

(deftest the-warning-is-quiet-while-the-carto-circuit-is-open
  (reset! carto-open? true)
  (is (= :allow (verdict [proposed-warn] "grep -rn defn src"))))

(deftest an-unjudgeable-circuit-keeps-the-warning
  (testing "breaker namespace absent, closed, half-open or a throwing probe"
    (doseq [circuit [(constantly nil)
                     (constantly {:state :closed})
                     (constantly {:state :half-open})
                     #(throw (ex-info "probe down" {}))]]
      (is (false? ((ss/make-carto-unavailable-pred circuit) {} {})))))
  (is (true? ((ss/make-carto-unavailable-pred (constantly {:state :open})) {} {}))))

;;; --- the denies stand --------------------------------------------------------

(def ^:private deny-table
  "[command rule-id] - every row must DENY under the full proposed set, with
   the carto circuit closed and open alike."
  [["sed -n 55,70p src/a/config.clj"            :guard/carto-first-no-shell-read-of-source]
   ["cat src/a/core.clj | grep defn"            :guard/carto-first-no-shell-read-of-source]
   ["grep -n defn src/a/core.clj"               :guard/carto-first-no-shell-read-of-source]
   ["head -40 cmd/main.go"                      :guard/carto-first-no-shell-read-of-source]
   ["sed -i s/a/b/ src/x.clj"                   :guard/carto-first-no-shell-read-of-source]
   ["echo '(ns x)' > src/x.clj"                 :guard/carto-first-no-shell-write-to-source]
   ["printf x | tee src/x.clj"                  :guard/carto-first-no-shell-write-to-source]])

(deftest denies-still-deny-beside-the-proposed-warning
  (doseq [open? [false true]
          [cmd rule-id] deny-table]
    (reset! carto-open? open?)
    (testing (str cmd " carto-open? " open?)
      (let [d (ge/decide [proposed-warn read-deny write-deny] (ev cmd))]
        (is (= :deny (:guard/verdict d)))
        (is (= rule-id (:guard/rule-id d)))))))

;;; --- the pure judgement --------------------------------------------------------

(deftest a-grep-the-lexer-cannot-see-falls-back-to-any-grep
  (is (true? (ss/code-search? "docker ps | grep x" {:engine-greps 2})))
  (is (false? (ss/code-search? "docker ps | grep x" {:engine-greps 1})))
  (is (false? (ss/code-search? nil {}))))
