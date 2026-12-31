;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.shell-search
  "Predicates for the carto-first shell rules.

   `:pred/shell-code-search`: the command runs a grep that searches CODE. A
   grep segment counts unless its input is a pipe whose producers name no
   source path: `docker ps | grep pg` and `git log | grep x` filter a
   program's output, `cat a.clj | grep x` and a grep over files do not.
   When the lexer sees fewer grep segments than the engine's tokenizer (a grep
   inside `$( )`, a script, a `-c` payload) the answer is the engine's: any
   grep at all.

   `:pred/carto-unavailable`: carto's :carto vector-store circuit is OPEN, so
   carto refuses reads and cannot be followed. Read from
   hive-carto.cartography.store-breaker without loading it. False when that
   namespace is not loaded, when the circuit is closed or half-open, and when
   the probe throws: a guard composed with `(not unavailable)` keeps its
   verdict whenever this cannot judge.

   `:pred/shell-git-history`: the command asks git a history question that
   `carto history` answers (see `git-history?`).

   `:pred/carto-history-loaded`: `carto history` is loaded in this image.

   `:pred/shell-listing-grep` lives in `hive-knowledge.guard.pred.listing-feed`
   and is registered here with the rest."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.carto-redirect :as carto-redirect]
            [hive-knowledge.guard.git-argv :as git]
            [hive-knowledge.guard.pred.listing-feed :as listing-feed]
            [hive-knowledge.guard.shell-lex :as lex]
            [hive-dsl.result :as r]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Promote (pure): code search
;;; ---------------------------------------------------------------------------

(def default-heads
  "Command names judged as a grep."
  #{"grep" "egrep" "fgrep"})

(def default-source-re
  "A word naming a source file."
  #"\.(clj[csxdwr]?|cljel|cljrs|bb|go|rs|zig|py|js|ts|java)\b")

(def ^:private flags-with-arg
  "grep flags whose argument is the NEXT word."
  #{"-e" "-f" "-A" "-B" "-C" "-m" "-d" "-D" "--regexp" "--file" "--include"
    "--exclude" "--exclude-dir" "--max-count" "--context" "--after-context"
    "--before-context"})

(defn- grep-operands
  "The pattern-or-path words of a grep's `args` and whether a pattern was
   given by flag: [operands pattern-flag? flag-words]."
  [args]
  (loop [[w & more] args ops [] pat? false flags []]
    (cond
      (nil? w)                   [ops pat? flags]
      (= "--" w)                 [(into ops more) pat? flags]
      (contains? flags-with-arg w)
      (recur (rest more) ops (or pat? (contains? #{"-e" "-f" "--regexp" "--file"} w))
             (conj flags w (first more)))
      (str/starts-with? w "-")   (recur more ops (or pat? (boolean (re-find #"^--(regexp|file)=" w))) (conj flags w))
      :else                      (recur more (conj ops w) pat? flags))))

(defn- named-non-source-file?
  "True when `path` names a file by an extension that is not a source one.
   A directory, an extension-less name and a shell variable are not."
  [path source-re]
  (and (not (str/includes? path "$"))
       (boolean (re-find #"\.[A-Za-z0-9*?\[\]]+$" (lex/basename path)))
       (not (re-find source-re path))))

(defn- code-grep?
  "True when grep `c`, at index `i` of `pipeline`, may search code.

   Fed by a pipe: only when a producer before it names a source path.
   Otherwise: unless its path operands are all named non-source files and no
   flag narrows it to source (`--include=*.clj`)."
  [pipeline i c source-re]
  (if (pos? i)
    (boolean (some (fn [p] (some #(re-find source-re %) (:words p)))
                   (subvec pipeline 0 i)))
    (let [[ops pat? flags] (grep-operands (rest (:words c)))
          paths            (if pat? ops (rest ops))]
      (not (and (seq paths)
                (every? #(named-non-source-file? % source-re) paths)
                (not-any? #(re-find source-re %) flags))))))

(defn code-search?
  "True when `command` runs a grep (a head in `heads`) that searches code.
   `engine-greps` is how many grep segments the engine's tokenizer sees; when
   the lexer sees fewer, the lexer is blind to some and the answer is true
   for any grep. Pure."
  [command {:keys [heads source-re engine-greps]
            :or   {heads default-heads source-re default-source-re}}]
  (if-not (string? command)
    false
    (let [pls   (lex/pipelines (lex/lex command))
          greps (for [pl pls
                      [i c] (map-indexed vector pl)
                      :when (contains? heads (lex/head-of c))]
                  (code-grep? pl i c source-re))]
      (boolean
       (if (< (count greps) (or engine-greps 0))
         true
         (some true? greps))))))

(m/=> code-search? [:=> [:cat :any :map] :boolean])

(defn- engine-grep-count [command heads]
  (count (filter #(contains? heads (some-> (first %) lex/basename))
                 (gm/command-segments command))))

(defn pred-shell-code-search
  "`:pred/shell-code-search`: see the namespace docstring. `:match/heads`
   overrides the grep heads."
  [event match-spec]
  (let [cmd   (gm/command-of event)
        heads (or (some-> (:match/heads match-spec) set) default-heads)]
    (boolean
     (when cmd
       (code-search? cmd {:heads heads
                          :engine-greps (engine-grep-count cmd heads)})))))

(m/=> pred-shell-code-search [:=> [:cat :map :any] :boolean])

(def search-heads
  "Command names that run a text search, for `pipe-filter-only?`."
  #{"grep" "egrep" "fgrep" "rgrep" "rg" "ripgrep" "ag" "ack" "ack-grep"})

(defn pipe-filter-only?
  "True when `command` runs a search and EVERY search it runs is a pipe filter:
   not the first stage of its pipeline, and no earlier stage names a source
   path. `docker ps | rg -i keycloak` filters a program's output and reads no
   source; `cat a.clj | rg x`, a search that
   is the first stage, and `find src | xargs rg x` (whose head is xargs, so no
   search stage is seen) are not. Pure."
  [command]
  (boolean
   (when (string? command)
     (let [stages (for [pl (lex/pipelines (lex/lex command))
                        [i c] (map-indexed vector pl)
                        :when (contains? search-heads (lex/head-of c))]
                    [pl i c])]
       (and (seq stages)
            (every? (fn [[_ i _]] (pos? i)) stages)
            (not (code-search? command {:heads search-heads})))))))

(m/=> pipe-filter-only? [:=> [:cat :any] :boolean])

(defn pred-shell-pipe-filter-only
  "`:pred/shell-pipe-filter-only`: see `pipe-filter-only?`."
  [event _match-spec]
  (pipe-filter-only? (gm/command-of event)))

(m/=> pred-shell-pipe-filter-only [:=> [:cat :map :any] :boolean])

(defn circuit-open?
  "True when `state`, a store-breaker snapshot, is an open circuit. Pure."
  [state]
  (= :open (:state state)))

(m/=> circuit-open? [:=> [:cat :any] :boolean])

;;; ---------------------------------------------------------------------------
;;; Promote (pure): git history
;;; ---------------------------------------------------------------------------

(defn git-subcommand
  "[subcommand args] of lexed `words` that run git, its global options
   dropped; nil when they do not run git. Pure."
  [words]
  (when-let [{:git/keys [sub args]} (git/parse words)]
    [sub args]))

(m/=> git-subcommand [:=> [:cat [:sequential :string]] [:maybe [:tuple :string [:vector :string]]]])

(def git-patch-flags
  "Flags whose output `carto history` does not reproduce (a diff, a stat, a
   graph). A git log carrying one is left alone."
  #{"-p" "-u" "--patch" "--stat" "--numstat" "--shortstat" "--dirstat" "--graph"
    "--word-diff" "--summary" "--cc" "--raw" "--compact-summary" "--check"})

(def ^:private glued-patch-prefixes ["--stat=" "--dirstat=" "--word-diff="])

(def history-file-extensions
  "Extensions that make a git log operand a file: source, data and docs."
  #{"clj" "cljs" "cljc" "cljx" "cljd" "cljw" "cljr" "cljel" "cljrs" "bb" "edn"
    "json" "md" "go" "rs" "zig" "py" "js" "ts" "java" "yml" "yaml" "toml" "sh" "el"})

(def ^:private glued-scope-flags
  "Short flags that scope a log when their value is glued: -L10,20:f, -Sfoo."
  #{"-L" "-S"})

(defn- patch-flag? [w]
  (or (contains? git-patch-flags w)
      (some #(str/starts-with? w %) glued-patch-prefixes)))

(defn- file-operand? [w]
  (let [base (lex/basename w)
        dot  (.lastIndexOf ^String base ".")]
    (and (pos? dot) (contains? history-file-extensions (subs base (inc dot))))))

(defn- glued-scope? [w]
  (and (> (count w) 2) (contains? glued-scope-flags (subs w 0 2))))

(defn git-history-query?
  "True when git `sub` with `args` asks what `carto history` answers: a path,
   range, pickaxe or follow-scoped log, a log piped into a grep (`grep?`),
   a blame, or a show of commit metadata. A log that prints a patch, a stat
   or a graph is not one. Pure."
  [sub args grep?]
  (let [operands (remove #(str/starts-with? % "-") args)]
    (cond
      (contains? #{"log" "whatchanged"} sub)
      (and (not-any? patch-flag? args)
           (boolean
            (or (some #{"--" "--follow" "-S"} args)
                (some glued-scope? args)
                (some file-operand? operands)
                grep?)))

      (contains? #{"blame" "annotate"} sub)
      true

      (= "show" sub)
      (boolean (and (some #{"--name-only" "--name-status" "--no-patch" "-s"} args)
                    (not-any? #(str/includes? % ":") operands)))

      :else false)))

(m/=> git-history-query? [:=> [:cat :string [:sequential :string] :any] :boolean])

(defn git-history?
  "True when `command` runs a git history query `carto history` answers. Pure."
  [command]
  (boolean
   (when (string? command)
     (some (fn [pl]
             (some (fn [[i c]]
                     (when-let [[sub args] (git-subcommand (:words c))]
                       (git-history-query?
                        sub args
                        (some #(contains? default-heads (lex/head-of %)) (subvec pl (inc i))))))
                   (map-indexed vector pl)))
           (lex/pipelines (lex/lex command))))))

(m/=> git-history? [:=> [:cat :any] :boolean])

(defn pred-shell-git-history
  "`:pred/shell-git-history`: see `git-history?`."
  [event _match-spec]
  (git-history? (gm/command-of event)))

(m/=> pred-shell-git-history [:=> [:cat :map :any] :boolean])

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(def carto-history-handler
  "The var whose presence means `carto history` can answer in this image."
  'hive-carto.cartography.handlers.history/handle-history)

(defn- loaded-var?
  "True when `sym` names a var in a namespace ALREADY loaded. Never loads."
  [sym]
  (boolean (some-> (find-ns (symbol (namespace sym))) (ns-resolve (symbol (name sym))))))

(def ^:dynamic *carto-history-loaded?*
  "Port: () -> boolean, read per call."
  #(loaded-var? carto-history-handler))

(defn pred-carto-history-loaded
  "`:pred/carto-history-loaded`: `carto history` is loaded in this image, so a
   rule that sends a git history query to it never strands the caller. False
   when the probe throws."
  [_event _match-spec]
  (boolean (r/guard Exception false (*carto-history-loaded?*))))

(m/=> pred-carto-history-loaded [:=> [:cat :any :any] :boolean])

(defn live-carto-circuit
  "The :carto slot's store-breaker snapshot, or nil when hive-carto's breaker
   namespace is not loaded. Never loads it."
  []
  (when (find-ns 'hive-carto.cartography.store-breaker)
    (when-let [snapshot (ns-resolve 'hive-carto.cartography.store-breaker 'snapshot)]
      (snapshot :carto))))

(defn make-carto-unavailable-pred
  "`:pred/carto-unavailable` over `circuit-fn`, (fn [] snapshot|nil)."
  [circuit-fn]
  (fn [_event _match-spec]
    (boolean (r/guard Exception false (circuit-open? (circuit-fn))))))

(m/=> make-carto-unavailable-pred [:=> [:cat ifn?] ifn?])

(m/=> live-carto-circuit [:=> [:cat] [:maybe :map]])

(def pred-carto-unavailable
  "`:pred/carto-unavailable` over the live breaker."
  (make-carto-unavailable-pred live-carto-circuit))

(defn register-preds!
  "Install `:pred/shell-code-search`, `:pred/carto-unavailable`,
   `:pred/shell-git-history`, `:pred/carto-history-loaded` and
   `:pred/shell-listing-grep`, and the carto-redirect enricher that completes
   their refusals with the exact call to run. Idempotent."
  []
  (gm/register-pred! :pred/shell-code-search #'pred-shell-code-search)
  (gm/register-pred! :pred/carto-unavailable #'pred-carto-unavailable)
  (gm/register-pred! :pred/shell-pipe-filter-only #'pred-shell-pipe-filter-only)
  (gm/register-pred! :pred/shell-git-history #'pred-shell-git-history)
  (gm/register-pred! :pred/carto-history-loaded #'pred-carto-history-loaded)
  (gm/register-pred! :pred/shell-listing-grep #'listing-feed/pred-shell-listing-grep)
  (carto-redirect/register!))

(m/=> register-preds! [:=> [:cat] :any])

