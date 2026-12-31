;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.carto-redirect-test
  "The carto-redirect enricher pinned three ways: every command in `cases` to
   the exact calls it must suggest (by hand and as a golden snapshot), the
   shape of any suggestion over generated commands, and mutants of the parts
   a cheap model depends on (the scope, the line range). Then one refusal
   through the engine, whose text must carry the call.

   Repository roots are a stub: /w/repo and /w/other are repositories, the
   rest of the filesystem is not. Home is /h."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-guard.core.engine :as ge]
            [hive-knowledge.guard.carto-redirect :as cr]
            [hive-test.mutation :as mut]
            [hive-test.trifecta :refer [deftrifecta]]))

(defn- stub-root [path]
  (some #(when (or (= path %) (str/starts-with? (str path) (str % "/"))) %) ["/w/repo" "/w/other"]))

(defn- ctx [cwd] {:cwd cwd :home "/h" :repo-root stub-root})

(defn calls-of
  "What `command`, run in `cwd`, is answered by: [command args] per call."
  [cwd command]
  (mapv (juxt :call/command :call/args)
        (cr/suggestions (ctx cwd) {:tool/name "Bash" :tool/input {:command command} :cwd cwd})))

(def ^:private R "/w/repo")

(defn- read-file [file & [a b]]
  ["carto read-file" (cond-> [[:file file]] a (conj [:start-line a] [:end-line b])
                       true (conj [:mode "raw"] [:scope R]))])

(def ^:private cases
  "case-id -> [command expected-calls], run in /w/repo."
  {:sed-range        ["sed -n 297,300p src/a.clj"           [(read-file "/w/repo/src/a.clj" 297 300)]]
   :sed-one-line     ["sed -n '12p' src/a.clj"              [(read-file "/w/repo/src/a.clj" 12 12)]]
   :head-n           ["head -n 40 src/a.clj"                [(read-file "/w/repo/src/a.clj" 1 40)]]
   :head-dash-n      ["head -40 src/a.clj"                  [(read-file "/w/repo/src/a.clj" 1 40)]]
   :cat              ["cat src/a.clj"                       [(read-file "/w/repo/src/a.clj")]]
   :tail-whole       ["tail -n 20 src/a.clj"                [(read-file "/w/repo/src/a.clj")]]
   :grep-name-file   ["grep -n defn-foo src/a.clj"          [["carto search" [[:name-pattern "/defn-foo/"] [:scope R]]]
                                                             (read-file "/w/repo/src/a.clj")]]
   :grep-phrase-file ["grep -n \"^(ns \" src/a.clj"         [["carto multi-search" [[:query "^(ns "] [:scopes [R]]]]
                                                             (read-file "/w/repo/src/a.clj")]]
   :grep-tree        ["grep -rn foo src"                    [["carto search" [[:name-pattern "/foo/"] [:scope R]]]]]
   :cd-then-grep     ["cd /w/other && grep -rn bar ."       [["carto search" [[:name-pattern "/bar/"] [:scope "/w/other"]]]]]
   :git-log-paths    ["git log --oneline -8 -- data/x.json src/b.clj"
                      [["carto history" [[:scope R] [:paths ["/w/repo/data/x.json" "/w/repo/src/b.clj"]] [:limit 8]]]]]
   :git-C-log-L      ["git -C /w/other log -L 3,9:src/c.clj"
                      [["carto history" [[:scope "/w/other"] [:file "/w/other/src/c.clj"] [:start-line 3] [:end-line 9]]]]]
   :git-blame-L      ["git blame -L 3,9 src/a.clj"
                      [["carto history" [[:scope R] [:file "/w/repo/src/a.clj"] [:start-line 3] [:end-line 9]]]]]
   :git-show         ["git show --name-only abc123"         [["carto history" [[:scope R] [:commit "abc123"]]]]]
   :listing-grep     ["ls src | grep -i bench"              [["glob" [[:path "/w/repo/src"] [:pattern "**/*bench*"]]]]]
   :grep-log-var     ["grep -n FAIL $L"                     []]
   :grep-doc         ["grep -n install README.md"           []]
   :grep-json-tree   ["grep -rn x data/out.json"            []]
   :grep-dot-in-repo ["grep -rn foo ."                      [["carto search" [[:name-pattern "/foo/"] [:scope R]]]]]
   :rg-in-repo       ["rg foo"                              [["carto search" [[:name-pattern "/foo/"] [:scope R]]]]]
   :tail-var         ["tail -c 300 $L"                      []]
   :cat-var          ["cat $F src/a.clj"                    [(read-file "/w/repo/src/a.clj")]]
   :ps-grep          ["ps aux | grep java"                  []]
   :plain            ["echo hi"                             []]
   :not-a-string     [nil                                   []]})

(deftest pinned-cases
  (doseq [[id [cmd expected]] (sort-by key cases)]
    (is (= expected (calls-of R cmd)) (str id ": " cmd))))

(deftest native-tools-are-redirected-too
  (is (= [(read-file "/w/repo/src/a.clj" 10 14)]
         (mapv (juxt :call/command :call/args)
               (cr/suggestions (ctx R) {:tool/name "Read"
                                        :tool/input {:file_path "/w/repo/src/a.clj" :offset 10 :limit 5}}))))
  (is (= [["carto search" [[:name-pattern "/foo/"] [:scope R]]] (read-file "/w/repo/src/a.clj")]
         (mapv (juxt :call/command :call/args)
               (cr/suggestions (ctx R) {:tool/name "Grep"
                                        :tool/input {:pattern "foo" :path "/w/repo/src/a.clj"}})))))

;;; ===========================================================================
;;; The trifecta
;;; ===========================================================================

(def ^:private gen-command
  (gen/let [parts (gen/vector (gen/elements ["sed -n 3,9p src/a.clj" "cat src/b.clj" "head -n 5 x.clj"
                                             "grep -rn foo src" "grep -n bar src/a.clj" "ls src | grep q"
                                             "git log -- a.clj" "git blame a.clj" "cd /w/other" "cd" "cd -"
                                             "ps aux | grep java" "echo hi" "tail f.clj"])
                              1 4)
            seps  (gen/vector (gen/elements ["; " " && "]) 3)]
    (apply str (first parts) (mapcat vector seps (rest parts)))))

(defn- scoped? [[_command args]]
  (boolean (some (fn [[k v]] (and (#{:scope :scopes :path} k) (some? v))) args)))

(deftrifecta calls-of-contract
  hive-knowledge.guard.carto-redirect-test/calls-of
  {:golden-path "test/golden/guard/carto-redirect-calls.edn"
   :apply?      true
   :cases       (into (sorted-map) (map (fn [[id [cmd _]]] [id [R cmd]])) cases)
   :gen         (gen/tuple (gen/elements [R "/w/repo/src" "/elsewhere" nil]) gen-command)
   :pred        (fn [out]
                  (and (vector? out)
                       (<= (count out) cr/max-calls)
                       (every? scoped? out)
                       (every? (fn [[command args]]
                                 (or (not= "carto read-file" command)
                                     (str/starts-with? (second (first args)) "/")))
                               out)))
   :num-tests   300
   :mutations   [["the scope is dropped"
                  (fn [cwd cmd] (mapv (fn [[c args]] [c (vec (remove #(#{:scope :scopes} (first %)) args))])
                                      (calls-of cwd cmd)))]
                 ["only one call is kept"
                  (fn [cwd cmd] (vec (take 1 (calls-of cwd cmd))))]
                 ["lines are dropped"
                  (fn [cwd cmd] (mapv (fn [[c args]] [c (vec (remove #(#{:start-line :end-line} (first %)) args))])
                                      (calls-of cwd cmd)))]]})

(defspec a-leading-cd-is-a-cwd 200
  (prop/for-all [cmd gen-command]
    (= (calls-of R (str "cd /w/other; " cmd)) (calls-of "/w/other" cmd))))

(mut/deftest-mutations sed-range-mutants-are-caught
  hive-knowledge.guard.carto-redirect/sed-range
  [["end off by one" (fn [w] (when-let [[a b] (cr/sed-range w)] [a (inc b)]))]
   ["single line widened" (fn [w] (when-let [[a b] (cr/sed-range w)] [a (if (= a b) (inc b) b)]))]
   ["reversed range accepted" (fn [w] (when (str/ends-with? (str w) "p") [1 1]))]]
  (fn []
    (is (= [297 300] (cr/sed-range "297,300p")))
    (is (= [12 12] (cr/sed-range "12p")))
    (is (nil? (cr/sed-range "9,3p")))
    (is (nil? (cr/sed-range "p")))
    (is (nil? (cr/sed-range "-n")))))

;;; ===========================================================================
;;; Through the engine: the refusal carries the call
;;; ===========================================================================

(deftest a-refusal-carries-the-call-to-run
  (let [rule  {:rule/id      :guard/carto-first-no-shell-read-of-source
               :rule/phases  #{:pre-tool}
               :rule/match   {:match/tool ["Bash"] :match/input-pattern "sed"}
               :rule/verdict :deny
               :rule/reason  "read it through carto"}
        event {:guard/phase :pre-tool :guard/harness :claude-code :cwd R
               :tool/name "Bash" :tool/input {:command "sed -n 297,300p src/a.clj"}}
        d     (binding [cr/*repo-root* stub-root]
                (ge/decide [rule] (cr/enrich event)))]
    (is (= :deny (:guard/verdict d)))
    (is (str/includes? (:guard/reason d)
                       "mcp__hive__code command=\"carto read-file\" file=\"/w/repo/src/a.clj\" start-line=297 end-line=300 mode=\"raw\" scope=\"/w/repo\""))))

(deftest enrich-keeps-an-existing-detail-and-is-total
  (binding [cr/*repo-root* stub-root]
    (let [ev {:cwd R :tool/name "Bash" :tool/input {:command "cat src/a.clj"}
              :guard/details {:guard/carto-first-shell-search "theirs"}}]
      (is (= "theirs" (get-in (cr/enrich ev) [:guard/details :guard/carto-first-shell-search])))
      (is (string? (get-in (cr/enrich ev) [:guard/details :guard/carto-first-no-shell-read-of-source]))))
    (is (= {:cwd R} (cr/enrich {:cwd R})))
    (is (= {:tool/input {:command "echo hi"}} (cr/enrich {:tool/input {:command "echo hi"}})))))
