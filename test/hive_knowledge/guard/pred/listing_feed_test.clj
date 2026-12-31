;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.listing-feed-test
  "`listing-grep-targets` pinned three ways, because a shell command is where
   a guard predicate is wrong quietly:

     golden    every case in `cases`, by hand (`pinned-cases`) AND as a
               snapshot (the trifecta's golden facet)
     property  totality and shape over generated commands (the trifecta's
               property facet), plus metamorphic laws below
     mutation  each Promote stage swapped for a plausible wrong one through
               `targets-with`; the golden cases must catch every mutant

   Every case runs in cwd /w with home /h, through the pure 3-arity."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-knowledge.guard.git-argv :as git]
            [hive-knowledge.guard.pred.listing-feed :as lf]
            [hive-knowledge.guard.shell-lex :as lex]
            [hive-test.trifecta :refer [deftrifecta]]))

(def ^:private W "/w")
(def ^:private H "/h")

(def ^:private motivating
  (str "cd /w; ls hive-mcp-wiki | grep -i -e meas -e bench -e assay; ls hive-mcp-www/data; "
       "git -C hive-mcp-www log --oneline -8 -- data/bench.json data/bench.edn "
       "src/hive_mcp_www/promote/bench.clj"))

(def ^:private cases
  "case-id -> [command expected-targets], run in /w with home /h."
  {:motivating          [motivating                                    ["/w/hive-mcp-wiki"]]
   :bare-ls             ["ls | grep x"                                 ["/w"]]
   :ls-dir              ["ls -la src | grep clj"                       ["/w/src"]]
   :tree-depth-value    ["tree -L 2 src | grep test"                   ["/w/src"]]
   :tree-no-dir         ["tree -L 2 | grep test"                       ["/w"]]
   :fd-pattern-first    ["fd history | rg clj"                         ["/w"]]
   :fd-dirs-after       ["fd -e clj history src test | grep x"         ["/w/src" "/w/test"]]
   :fd-search-path      ["fd x --search-path /opt/y | grep z"          ["/opt/y"]]
   :find-dot            ["find . -name '*.clj' | grep carto"           ["/w"]]
   :find-options-first  ["find -L src test -type f | grep x"           ["/w/src" "/w/test"]]
   :git-ls-files        ["git ls-files | grep history"                 ["/w"]]
   :git-C               ["git -C repo ls-files | grep h"               ["/w/repo"]]
   :git-C-composed      ["git -C /abs -C sub ls-tree -r HEAD | grep h" ["/abs/sub"]]
   :cd-relative         ["cd sub && ls | grep x"                       ["/w/sub"]]
   :cd-bare-is-home     ["cd && ls | grep x"                           ["/h"]]
   :cd-dash-unknown     ["cd - && ls | grep x"                         []]
   :cd-dash-absolute    ["cd - && ls /abs | grep x"                    ["/abs"]]
   :cd-chain            ["cd /x; cd y; ls | rg z"                      ["/x/y"]]
   :pushd               ["pushd /tmp && ls | grep x"                   ["/tmp"]]
   :tilde               ["ls ~/.m2 | grep guard"                       ["/h/.m2"]]
   :normalized          ["ls a/../b ./c | grep x"                      ["/w/b" "/w/c"]]
   :dash-dash-operand   ["ls -- -weird | grep x"                       ["/w/-weird"]]
   :ls-value-flags      ["ls --ignore=*.o -I tmp src | grep x"         ["/w/src"]]
   :grep-reads-file     ["ls | grep x notes.txt"                       []]
   :grep-reads-stdin    ["ls | grep -e x -"                            ["/w"]]
   :grep-pattern-flag   ["ls | grep -e x"                              ["/w"]]
   :through-sort        ["ls | sort | grep x"                          ["/w"]]
   :once-each           ["ls src | grep x; ls src | grep y"            ["/w/src"]]
   :listing-unpiped     ["ls src"                                      []]
   :no-filter           ["ls | wc -l"                                  []]
   :not-a-listing       ["ps aux | grep java"                          []]
   :git-log-not-listing ["git log | grep fix"                          []]
   :listing-downstream  ["grep x | ls"                                 []]
   :listing-after-filter ["ls a | grep x | ls b"                       ["/w/a"]]
   :not-a-string        [nil                                           []]})

;;; ===========================================================================
;;; Golden, by hand
;;; ===========================================================================

(deftest pinned-cases
  (doseq [[id [cmd expected]] (sort-by key cases)]
    (is (= expected (lf/listing-grep-targets W cmd H)) (str id ": " cmd))))

;;; ===========================================================================
;;; The trifecta: golden snapshot, property, mutation
;;; ===========================================================================

(def ^:private segments
  "Pieces commands are generated from: listings, filters, other programs, and
   cds, each spelled the ways the cases above spell them."
  {:listing ["ls" "ls src" "ls -la a b" "tree -L 2 d" "find . -name x" "find -L s -type f"
             "fd p dir" "fd -e clj p" "git ls-files" "git -C r ls-files" "ls ~/x" "ls /abs"]
   :filter  ["grep x" "rg y" "grep -e z" "grep x file.txt" "grep -e x -" "egrep q"]
   :other   ["sort" "wc -l" "echo hi" "cat f" "head -3" "git log"]
   :cd      ["cd sub" "cd /abs" "cd" "cd -" "cd .." "pushd /p"]})

(def ^:private gen-pipeline
  (gen/let [n     (gen/choose 1 3)
            parts (gen/vector (gen/one-of [(gen/elements (:listing segments))
                                           (gen/elements (:filter segments))
                                           (gen/elements (:other segments))])
                              n)]
    (str/join " | " parts)))

(def ^:private gen-command
  (gen/let [units (gen/vector (gen/one-of [gen-pipeline (gen/elements (:cd segments))]) 1 4)
            seps  (gen/vector (gen/elements ["; " " && " " || "]) 3)]
    (apply str (first units) (mapcat vector seps (rest units)))))

(defn- swap-stage [k f]
  (fn [cwd command home] (lf/targets-with (assoc lf/default-stages k f) cwd command home)))

(deftrifecta listing-grep-targets-contract
  hive-knowledge.guard.pred.listing-feed/listing-grep-targets
  {:golden-path "test/golden/guard/listing-feed-targets.edn"
   :apply?      true
   :cases       (into (sorted-map) (map (fn [[id [cmd _]]] [id [W cmd H]])) cases)
   :gen         (gen/tuple (gen/elements [W "/w/deep" nil]) gen-command (gen/return H))
   :pred        (fn [out]
                  (and (vector? out)
                       (every? #(and (string? %) (str/starts-with? % "/")) out)
                       (= out (vec (distinct out)))))
   :num-tests   300
   :mutations   [["cd is ignored"
                  (swap-stage :walk
                              (fn [ctx steps]
                                (into [] (comp (filter #(= :pipeline (:step/kind %)))
                                               (map (fn [s] {:ctx ctx :pipeline (:step/pipeline s)})))
                                      steps)))]
                 ["a listing counts without a filter"
                  (swap-stage :feeds (fn [pl] (filterv lf/listing-program pl)))]
                 ["a filter reading a file still reads the pipe"
                  (swap-stage :feeds
                              (fn [pl]
                                (if-let [i (last (keep-indexed
                                                  (fn [i c] (when (and (pos? i)
                                                                       (contains? lf/filter-programs (lex/head-of c)))
                                                              i))
                                                  pl))]
                                  (filterv lf/listing-program (subvec pl 0 i))
                                  [])))]
                 ["a listing downstream of the filter counts"
                  (swap-stage :feeds
                              (fn [pl] (if (some lf/reads-pipe? (rest pl)) (filterv lf/listing-program pl) [])))]
                 ["flag values read as directories"
                  (swap-stage :targets-of
                              (fn [ctx c]
                                (lf/targets-of ctx (update c :words
                                                           (fn [ws] (into [(first ws)]
                                                                          (remove #(str/starts-with? % "-"))
                                                                          (rest ws)))))))]
                 ["every cd goes home"
                  (swap-stage :walk
                              (fn [ctx steps]
                                (lf/walk ctx (mapv #(if (= :cd (:step/kind %)) (assoc % :step/dir nil) %)
                                                   steps))))]]})

;;; ===========================================================================
;;; Metamorphic laws
;;; ===========================================================================

(defspec a-leading-absolute-cd-is-a-cwd 200
  (prop/for-all [cmd gen-command]
    (= (lf/listing-grep-targets W (str "cd /z; " cmd) H)
       (lf/listing-grep-targets "/z" cmd H))))

(defspec a-leading-plain-command-changes-nothing 200
  (prop/for-all [cmd gen-command]
    (= (lf/listing-grep-targets W cmd H)
       (lf/listing-grep-targets W (str "echo start; " cmd) H))))

(defspec sequencing-unions-in-order 200
  (prop/for-all [a gen-pipeline b gen-pipeline]
    (= (lf/listing-grep-targets W (str a "; " b) H)
       (vec (distinct (concat (lf/listing-grep-targets W a H)
                              (lf/listing-grep-targets W b H)))))))

(defspec no-pipe-no-targets 200
  (prop/for-all [units (gen/vector (gen/elements (concat (:listing segments) (:other segments)
                                                         (:cd segments)))
                                   1 4)]
    (= [] (lf/listing-grep-targets W (str/join " && " units) H))))

(defspec every-listing-fed-to-grep-names-a-directory 200
  (prop/for-all [l (gen/elements (remove #(str/includes? % "~") (:listing segments)))]
    (seq (lf/listing-grep-targets W (str l " | grep x") H))))

(defspec the-predicate-is-total 300
  (prop/for-all [cwd (gen/one-of [(gen/return nil) gen/string-ascii])
                 cmd (gen/one-of [gen/string gen/string-ascii (gen/return nil)])]
    (vector? (lf/listing-grep-targets cwd cmd H))))

;;; ===========================================================================
;;; The stages, alone
;;; ===========================================================================

(deftest split-argv-reads-value-flags-and-the-end-of-flags
  (is (= {:operands ["src"] :flag-values [["-L" "2"]]}
         (lf/split-argv ["-L" "2" "-a" "src"] #{"-L"})))
  (is (= {:operands ["-x" "y"] :flag-values []} (lf/split-argv ["--" "-x" "y"] #{})))
  (is (= {:operands ["-"] :flag-values []} (lf/split-argv ["-"] #{})))
  (is (= {:operands [] :flag-values [["-L" nil]]} (lf/split-argv ["-L"] #{"-L"}))))

(deftest reads-pipe-is-about-files-after-the-pattern
  (let [c (fn [s] (first (lex/lex s)))]
    (is (true? (lf/reads-pipe? (c "grep x"))))
    (is (false? (lf/reads-pipe? (c "grep x f.txt"))))
    (is (true? (lf/reads-pipe? (c "grep -e x"))))
    (is (false? (lf/reads-pipe? (c "grep -e x f.txt"))))
    (is (true? (lf/reads-pipe? (c "grep --regexp=x"))))
    (is (true? (lf/reads-pipe? (c "rg -g '*.clj' y"))))
    (is (false? (lf/reads-pipe? (c "sort"))))))

(deftest cd-to-moves-the-context
  (is (= "/w/a" (:cwd (lf/cd-to {:cwd W :home H} "a"))))
  (is (= "/h" (:cwd (lf/cd-to {:cwd W :home H} nil))))
  (is (nil? (:cwd (lf/cd-to {:cwd W :home H} "-"))))
  (is (= "/" (:cwd (lf/cd-to {:cwd W :home H} "../..")))))

(deftest git-argv-composes-C
  (is (= {:git/sub "ls-files" :git/args [] :git/dir "a/b"} (git/parse ["git" "-C" "a" "-C" "b" "ls-files"])))
  (is (= "/b" (:git/dir (git/parse ["git" "-C" "a" "-C" "/b" "status"]))))
  (is (= "log" (:git/sub (git/parse ["git" "-c" "x=y" "--no-pager" "log"]))))
  (is (nil? (git/parse ["git" "-C" "a"])))
  (is (nil? (git/parse ["ls"]))))
