;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.listing-feed
  "`:pred/shell-listing-grep`: a shell command that LISTS a workspace
   directory and pipes the listing into a text search (`ls dir | grep x`,
   `find . | rg y`, `git ls-files | grep z`). That is the shell asking which
   files are named like x. hive answers it by name (fs glob, project find,
   carto search), so a rule refuses it.

   Strata, each with one job:
     Value objects  Context, Step, Placed, Targets
     Registries     listing-programs, filter-programs  (data: a new program
                    is a new entry, no code changes)
     Promote        steps   lexed commands -> cd steps and pipelines
                    walk    steps x Context -> pipelines placed in their cwd
                    feeds   pipeline -> the listings a pipe-reading filter sees
                    targets-of  listing x Context -> the directories it lists
     Facade         listing-grep-targets, listing-grep?
     Boundary       in-workspace-dir?, *in-workspace?*, pred-shell-listing-grep

   Everything above Boundary is pure and total over any string."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.git-argv :as git]
            [hive-knowledge.guard.shell-lex :as lex]
            [malli.core :as m]
            [hive-dsl.result :refer [guard rescue]])
  (:import (java.nio.file Paths)))

;;; ===========================================================================
;;; Value objects
;;; ===========================================================================

(def Context
  "Where a command runs: its working directory (nil when it cannot be known,
   as after `cd -`) and the directory `~` and a bare `cd` name."
  [:map [:cwd [:maybe :string]] [:home :string]])

(def Pipeline [:vector lex/SimpleCommand])

(def Step
  "A lone `cd` that moves the directory, or a pipeline that runs in it."
  [:multi {:dispatch :step/kind}
   [:cd [:map [:step/kind [:= :cd]] [:step/dir [:maybe :string]]]]
   [:pipeline [:map [:step/kind [:= :pipeline]] [:step/pipeline Pipeline]]]])

(def Placed
  "A pipeline and the Context it runs in."
  [:map [:ctx Context] [:pipeline Pipeline]])

(def Targets
  "Absolute, normalized directories, in command order, each once."
  [:vector :string])

;;; ===========================================================================
;;; Registries
;;; ===========================================================================

(def listing-programs
  "Programs whose output is a list of file names, by command name, and how
   their argv names the directories they list:
     :operands     :all          every operand is a directory
                   :after-first  the first operand is a pattern (fd)
                   :start-points the operands before find's first expression
                   :git          the directory git runs in (`-C` applied)
     :value-flags  flags whose value is the NEXT word, never a directory
     :dir-flags    flags whose next word IS a directory
     :subcommands  for :git, the subcommands that list files"
  (let [fd {:operands    :after-first
            :value-flags #{"-e" "--extension" "-t" "--type" "-d" "--max-depth"
                           "--min-depth" "--exact-depth" "-E" "--exclude" "-S" "--size"
                           "--changed-within" "--changed-before" "-o" "--owner" "-j"
                           "--threads" "--max-results" "-c" "--color" "--path-separator"}
            :dir-flags   #{"--search-path" "--base-directory"}}]
    {"ls"     {:operands    :all
               :value-flags #{"-I" "--ignore" "-w" "--width" "-T" "--tabsize" "--hide"
                              "--block-size" "--sort" "--time" "--format"
                              "--quoting-style" "--indicator-style" "--time-style"}}
     "tree"   {:operands    :all
               :value-flags #{"-L" "-P" "-I" "-o" "--filelimit" "--charset" "--sort"
                              "--timefmt"}}
     "fd"     fd
     "fdfind" fd
     "find"   {:operands :start-points}
     "git"    {:operands :git :subcommands #{"ls-files" "ls-tree"}}}))

(def filter-programs
  "Programs that filter text, by command name: the flags that give the
   pattern, and the flags whose value is the NEXT word. A filter reads the
   pipe only when no file operand is left after its pattern."
  (let [grep {:pattern-flags #{"-e" "--regexp" "-f" "--file"}
              :value-flags   #{"-e" "--regexp" "-f" "--file" "-A" "-B" "-C" "-m" "-d"
                               "-D" "--include" "--exclude" "--exclude-dir" "--max-count"
                               "--context" "--after-context" "--before-context" "--label"}}
        rg   {:pattern-flags #{"-e" "--regexp" "-f" "--file"}
              :value-flags   #{"-e" "--regexp" "-f" "--file" "-A" "-B" "-C" "-m" "-g"
                               "--glob" "--iglob" "-t" "--type" "-T" "--type-not" "-M"
                               "--max-columns" "-j" "--threads" "--max-count" "--context"
                               "--after-context" "--before-context" "--color" "-r"
                               "--replace"}}]
    {"grep" grep "egrep" grep "fgrep" grep "rg" rg "ag" rg "ack" rg}))

(def cd-programs
  "Programs that move the directory the commands after them run in."
  #{"cd" "pushd"})

(def ^:private glued-pattern-prefixes
  "A pattern given glued to its long flag."
  ["--regexp=" "--file="])

(def ^:private find-expression-starts
  "The first character of a find expression word: an option, a group, a not."
  #{\- \( \!})

;;; ===========================================================================
;;; Promote: argv
;;; ===========================================================================

(defn- flag? [w]
  (and (str/starts-with? w "-") (not= "-" w)))

(defn split-argv
  "The operands of `args` and the [flag value] pairs of the flags in
   `value-flags`, each of which takes the NEXT word. `--` ends the flags; a
   lone `-` is an operand (stdin). Pure."
  [args value-flags]
  (loop [ws (seq args) ops [] vals []]
    (if-not ws
      {:operands ops :flag-values vals}
      (let [[w & more] ws]
        (cond
          (= "--" w)                {:operands (into ops more) :flag-values vals}
          (contains? value-flags w) (recur (next more) ops (conj vals [w (first more)]))
          (flag? w)                 (recur more ops vals)
          :else                     (recur more (conj ops w) vals))))))

(m/=> split-argv [:=> [:cat [:sequential :string] [:set :string]]
                  [:map [:operands [:vector :string]]
                   [:flag-values [:vector [:tuple :string [:maybe :string]]]]]])

(defn reads-pipe?
  "True when lexed command `c` is a filter that reads the pipe: no file
   operand is left after its pattern, or one of them is `-`. False for any
   other program. Pure."
  [c]
  (boolean
   (when-let [{:keys [pattern-flags value-flags]} (get filter-programs (lex/head-of c))]
     (let [args     (rest (:words c))
           {:keys [operands flag-values]} (split-argv args value-flags)
           by-flag? (or (some (fn [[f _]] (contains? pattern-flags f)) flag-values)
                        (some (fn [w] (some #(str/starts-with? w %) glued-pattern-prefixes))
                              args))
           files    (if by-flag? operands (rest operands))]
       (or (empty? files) (some #{"-"} files))))))

(m/=> reads-pipe? [:=> [:cat :map] :boolean])

(defn listing-program
  "The `listing-programs` entry lexed command `c` runs, or nil. git counts
   only with a listing subcommand. Pure."
  [c]
  (let [p (get listing-programs (lex/head-of c))]
    (if (= :git (:operands p))
      (when (contains? (:subcommands p) (:git/sub (git/parse (:words c)))) p)
      p)))

(m/=> listing-program [:=> [:cat :map] [:maybe :map]])

;;; ===========================================================================
;;; Promote: directories
;;; ===========================================================================

(defn- normalize
  "`p` with `.` and `..` segments folded. String work only, no filesystem;
   nil when the platform refuses the string as a path."
  [^String p]
  (rescue nil (str (.normalize (Paths/get p (make-array String 0))))))

(defn resolve-dir
  "`path` as an absolute normalized directory in `ctx`: `~` is home, a
   relative path joins the cwd. nil when it is relative and the cwd is
   unknown. Pure."
  [{:keys [cwd home]} path]
  (let [p (cond
            (= "~" path)                 home
            (str/starts-with? path "~/") (str home (subs path 1))
            :else                        path)]
    (cond
      (str/starts-with? p "/") (normalize p)
      (str/blank? cwd)         nil
      :else                    (normalize (str cwd "/" p)))))

(m/=> resolve-dir [:=> [:cat Context :string] [:maybe :string]])

(defn cd-to
  "`ctx` after `cd dir`: no dir is home, `-` is unknown (the previous
   directory is not tracked), anything else resolves against the cwd. Pure."
  [ctx dir]
  (assoc ctx :cwd (cond
                    (nil? dir)  (:home ctx)
                    (= "-" dir) nil
                    :else       (resolve-dir ctx dir))))

(m/=> cd-to [:=> [:cat Context [:maybe :string]] Context])

;;; ===========================================================================
;;; Promote: the pipeline
;;; ===========================================================================

(defn- cd-dir
  "The directory operand of a cd's `words`: the first word after it that is
   not a flag (a lone `-` is one), or nil."
  [words]
  (first (remove flag? (rest words))))

(defn steps
  "Lexed commands `cmds` as Steps: a lone cd moves the directory, anything
   else is a pipeline. Pure."
  [cmds]
  (mapv (fn [pl]
          (let [[c] pl]
            (if (and (= 1 (count pl)) (contains? cd-programs (lex/head-of c)))
              {:step/kind :cd :step/dir (cd-dir (:words c))}
              {:step/kind :pipeline :step/pipeline pl})))
        (lex/pipelines cmds)))

(m/=> steps [:=> [:cat [:sequential :map]] [:vector Step]])

(defn walk
  "Every pipeline of `steps`, Placed in `ctx` as moved by each cd before it.
   Pure."
  [ctx steps]
  (:placed
   (reduce (fn [{:keys [ctx] :as acc} {:step/keys [kind dir pipeline]}]
             (if (= :cd kind)
               (assoc acc :ctx (cd-to ctx dir))
               (update acc :placed conj {:ctx ctx :pipeline pipeline})))
           {:ctx ctx :placed []}
           steps)))

(m/=> walk [:=> [:cat Context [:sequential Step]] [:vector Placed]])

(defn feeds
  "The listings of `pipeline` upstream of a filter that reads the pipe, in
   pipeline order. Pure."
  [pipeline]
  (if-let [last-filter (last (keep-indexed (fn [i c] (when (and (pos? i) (reads-pipe? c)) i))
                                           pipeline))]
    (into [] (filter listing-program) (subvec pipeline 0 last-filter))
    []))

(m/=> feeds [:=> [:cat Pipeline] Pipeline])

(defn- find-start-points
  "find's start points: the words after its leading -H/-L/-P options and
   before its first expression (`-name`, `(`, `!`); `.` when none."
  [args]
  (let [pts (->> args
                 (drop-while #{"-H" "-L" "-P"})
                 (take-while #(not (contains? find-expression-starts (first %)))))]
    (if (seq pts) pts ["."])))

(defn targets-of
  "The directories listing `c`, run in `ctx`, lists, resolved. A listing that
   names none lists the cwd. Pure."
  [ctx c]
  (let [{:keys [operands value-flags dir-flags]} (listing-program c)
        args (vec (rest (:words c)))
        dirs (case operands
               :git          [(or (:git/dir (git/parse (:words c))) ".")]
               :start-points (find-start-points args)
               (let [dir-flags (or dir-flags #{})
                     {ops :operands fv :flag-values}
                     (split-argv args (into (or value-flags #{}) dir-flags))
                     named (concat (if (= :after-first operands) (rest ops) ops)
                                   (keep (fn [[f v]] (when (contains? dir-flags f) v)) fv))]
                 (if (seq named) named ["."])))]
    (into [] (keep #(resolve-dir ctx %)) dirs)))

(m/=> targets-of [:=> [:cat Context :map] [:vector :string]])

;;; ===========================================================================
;;; Facade
;;; ===========================================================================

(def default-stages
  "The four Promote stages the facade composes. Vars, so a reload of a stage
   reaches the facade, and data, so a variant (a test's mutant, a new shell
   dialect) swaps one stage without touching the others."
  {:steps #'steps :walk #'walk :feeds #'feeds :targets-of #'targets-of})

(defn targets-with
  "Targets of `command` run in `cwd` with `home`, through `stages` (see
   `default-stages`): lex, then steps, walk, feeds and targets-of, each
   directory once. Pure when the stages are."
  [{:keys [steps walk feeds targets-of]} cwd command home]
  (if-not (string? command)
    []
    (->> (walk {:cwd cwd :home home} (steps (lex/lex command)))
         (mapcat (fn [{:keys [ctx pipeline]}]
                   (mapcat #(targets-of ctx %) (feeds pipeline))))
         distinct
         vec)))

(def Stages
  "The four Promote stages `targets-with` composes (see `default-stages`)."
  [:map
   [:steps [:=> [:cat [:sequential :map]] [:vector Step]]]
   [:walk [:=> [:cat Context [:sequential Step]] [:vector Placed]]]
   [:feeds [:=> [:cat Pipeline] Pipeline]]
   [:targets-of [:=> [:cat Context :map] [:vector :string]]]])

(m/=> targets-with [:=> [:cat Stages [:maybe :string] :any :string] Targets])

(defn listing-grep-targets
  "The directories of every file listing that `command`, run in `cwd`, pipes
   into a text search: Targets, absolute and normalized, in command order,
   each once. `home` is what `~` and a bare `cd` name; the 2-arity reads it
   from the JVM. A relative listing after `cd -` names nothing. Pure in the
   3-arity."
  ([cwd command]
   (listing-grep-targets cwd command (or (System/getProperty "user.home") "/")))
  ([cwd command home]
   (targets-with default-stages cwd command home)))

(m/=> listing-grep-targets [:function
                            [:=> [:cat [:maybe :string] :any] Targets]
                            [:=> [:cat [:maybe :string] :any :string] Targets]])

(defn listing-grep?
  "True when `command`, run in `cwd`, pipes a listing of a directory
   `in-workspace?` holds into a text search."
  [cwd command in-workspace?]
  (boolean (some in-workspace? (listing-grep-targets cwd command))))

(m/=> listing-grep? [:=> [:cat [:maybe :string] :any ifn?] :boolean])

;;; ===========================================================================
;;; Boundary
;;; ===========================================================================

(def workspace-markers
  "A directory holding one of these, or under one that does, is a workspace."
  [".hive-project.edn" ".git"])

(defn in-workspace-dir?
  "True when `dir` or an ancestor holds a `workspace-markers` entry."
  [dir]
  (boolean
   (when (and (string? dir) (not (str/blank? dir)))
     (loop [f (.getAbsoluteFile (java.io.File. ^String dir))]
       (cond
         (nil? f)                                                         false
         (some #(.exists (java.io.File. f ^String %)) workspace-markers) true
         :else                                                            (recur (.getParentFile f)))))))

(def ^:dynamic *in-workspace?*
  "Port: (dir) -> boolean, read per call."
  in-workspace-dir?)

(defn pred-shell-listing-grep
  "`:pred/shell-listing-grep` over `*in-workspace?*`. False when it cannot
   judge."
  [event _match-spec]
  (guard Exception false
    (listing-grep? (:cwd event) (gm/command-of event) *in-workspace?*)))

(m/=> in-workspace-dir? [:=> [:cat :any] :boolean])
(m/=> pred-shell-listing-grep [:=> [:cat :map :any] :boolean])
