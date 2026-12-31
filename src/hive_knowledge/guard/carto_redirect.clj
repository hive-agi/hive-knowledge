;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.carto-redirect
  "An enricher that completes every carto-first refusal with the EXACT call
   that answers the same question in this repository.

   Measured 2026-11-26 (hive-assay carto lab, haiku, 10 tasks x 3): with the
   guard on, carto adoption rose from 0 to 1.37 calls a task, and shell
   re-verification after a carto call fell from 0.30 to 0.17. An early
   reading of passes falling from 29/30 to 24/30 was a budget-cap artifact:
   the trial reserver killed the costliest trials, not the guard. The traces
   still showed the gap this enricher closes: the refusal named a tool, the
   model called it with no scope, and got a near-empty answer. A refusal that
   hands over a call which works HERE does not strand anyone.

     sed -n 297,300p src/a.clj  ->  carto read-file file=<abs> start-line=297
                                    end-line=300 mode=raw scope=<repo root>
     grep -n foo src/a.clj      ->  carto search name-pattern=/foo/ scope=..
                                    + carto read-file of the file
     git log -- data/x.json     ->  carto history paths=[..] scope=..
     ls dir | grep x            ->  fs glob path=<dir> pattern=**/*x*
     Read of a .clj             ->  carto read-file file=<abs> [lines]

   Strata:
     Value objects  Call, Ctx
     Promote        one recognizer per question, all pure: range-print,
                    file-print, grep, git history, listing feed, the native
                    Read and Grep tools; `suggestions`; `render`, `detail`
     Boundary       repo-root-of, *repo-root*, `enrich`, `register!`"
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.git-argv :as git]
            [hive-knowledge.guard.pred.listing-feed :as lf]
            [hive-knowledge.guard.shell-lex :as lex]
            [malli.core :as m]))

;;; ===========================================================================
;;; Value objects
;;; ===========================================================================

(def Call
  "One tool call to suggest: the tool, its command, and its arguments in the
   order they are rendered."
  [:map
   [:call/tool :string]
   [:call/command :string]
   [:call/args [:vector [:tuple :keyword :any]]]])

(def Ctx
  "Where the refused command ran: cwd, home, and a function from an absolute
   path to the root of the repository holding it (nil when none)."
  [:map [:cwd [:maybe :string]] [:home :string] [:repo-root ifn?]])

(def redirect-rule-ids
  "The carto-first rules whose refusal this detail completes."
  [:guard/carto-first-no-shell-read-of-source
   :guard/carto-first-no-native-read-of-clojure-source
   :guard/carto-first-native-read-of-polyglot-source
   :guard/carto-first-no-grep-tool-over-source-file
   :guard/carto-first-no-fs-read-of-source
   :guard/carto-first-no-shell-source-search
   :guard/carto-first-shell-search
   :guard/carto-first-no-shell-git-history
   :guard/carto-first-no-shell-listing-grep])

(def max-calls
  "A refusal lists at most this many calls."
  3)

;;; ===========================================================================
;;; Promote: shared reading
;;; ===========================================================================

(defn- carto [command args] {:call/tool "mcp__hive__code" :call/command command :call/args args})

(defn- flag? [w] (and (str/starts-with? w "-") (not= "-" w)))

(defn- absolute
  "`path` as an absolute normalized path in `ctx`, or nil."
  [ctx path]
  (lf/resolve-dir ctx path))

(defn- root-of
  "The repository root holding absolute `path` in `ctx`, else the cwd, else
   nil: a call that cannot name where to look is not suggested."
  [{:keys [repo-root cwd]} path]
  (or (when path (repo-root path)) cwd))

(defn- parent-dir [^String abs]
  (let [i (.lastIndexOf abs "/")] (if (pos? i) (subs abs 0 i) "/")))

(defn read-file-call
  "`carto read-file` of `file` in `ctx`, lines `start`..`end` when given; nil
   for a path held in a shell variable (`$L`), which names no file carto can read."
  [ctx file start end]
  (when-let [abs (and (string? file) (not (str/includes? file "$")) (absolute ctx file))]
    (carto "carto read-file"
           (cond-> [[:file abs]]
             start (conj [:start-line start] [:end-line (or end start)])
             true  (conj [:mode "raw"] [:scope (or (root-of ctx abs) (parent-dir abs))])))))

(def ^:private identifier-chars
  "Characters a Clojure (or Go, Rust, Zig) name is made of."
  (set "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_?!*+<>=./'"))

(defn- identifier? [s]
  (boolean (and (string? s) (seq s) (every? identifier-chars s))))

(defn search-call
  "The carto question for a text `pattern` in the repository of `ctx`: a name
   search when the pattern is a name, a multi-search query otherwise."
  [ctx pattern]
  (when-let [root (root-of ctx (:cwd ctx))]
    (if (identifier? pattern)
      (carto "carto search" [[:name-pattern (str "/" pattern "/")] [:scope root]])
      (carto "carto multi-search" [[:query pattern] [:scopes [root]]]))))

;;; ===========================================================================
;;; Promote: recognizers, one per question
;;; ===========================================================================

(defn- parse-pos [s] (when-let [n (and (string? s) (parse-long s))] (when (pos? n) n)))

(defn sed-range
  "[start end] of a sed print address `w` (`297,300p` or `12p`), or nil."
  [w]
  (when (and (string? w) (str/ends-with? w "p"))
    (let [body (subs w 0 (dec (count w)))]
      (if-let [i (str/index-of body ",")]
        (let [a (parse-pos (subs body 0 i)) b (parse-pos (subs body (inc i)))]
          (when (and a b (<= a b)) [a b]))
        (when-let [a (parse-pos body)] [a a])))))

(m/=> sed-range [:=> [:cat :any] [:maybe [:tuple pos-int? pos-int?]]])

(defn- range-print-calls
  "`sed -n A,Bp file` and `head -n N file`: a read of those lines."
  [ctx {:keys [words] :as c}]
  (let [args (vec (rest words))]
    (case (lex/head-of c)
      "sed"  (let [rng   (some sed-range args)
                   files (remove #(or (flag? %) (sed-range %) (= "-e" %)) args)]
               (when rng (keep #(read-file-call ctx % (first rng) (second rng)) files)))
      "head" (let [n     (or (some-> (second (drop-while #(not= "-n" %) args)) parse-pos)
                             (some #(when (flag? %) (parse-pos (subs % 1))) args))
                   files (remove #(or (flag? %) (= (str n) %)) args)]
               (keep #(read-file-call ctx % (when n 1) n) files))
      nil)))

(def ^:private whole-file-printers #{"cat" "less" "more" "bat" "batcat" "nl" "tail" "view"})

(defn- file-print-calls
  "`cat`, `less`, `tail` and friends of a file: a raw read of the file."
  [ctx {:keys [words] :as c}]
  (when (contains? whole-file-printers (lex/head-of c))
    (let [value-flags (if (= "tail" (lex/head-of c)) #{"-n" "--lines" "-c" "--bytes"} #{})
          {:keys [operands]} (lf/split-argv (vec (rest words)) value-flags)]
      (keep #(read-file-call ctx % nil nil) operands))))

(def ^:private source-exts [".clj" ".cljs" ".cljc" ".cljd" ".bb" ".edn" ".go" ".rs" ".zig"])

(def ^:private source-segments #{"src" "test" "dev"})

(defn- source-file? [p] (boolean (some #(str/ends-with? p %) source-exts)))

(defn- source-tree? [p]
  (let [wrapped (str "/" p "/")]
    (boolean (some #(str/includes? wrapped (str "/" % "/")) source-segments))))

(defn- recursive? [head words]
  (or (contains? #{"rg" "ag" "ack"} head)
      (some (fn [w] (or (= "--recursive" w)
                        (and (str/starts-with? w "-") (not (str/starts-with? w "--"))
                             (some #{\r \R} w))))
            words)))

(defn- code-target?
  "True when a search over `paths` asks a CODE question: a path is a source
   file or a source tree, or the search walks the repository the command runs
   in. A path held in a shell variable (`$L`) or naming another kind of file
   (a log, a doc) is not one."
  [ctx head words paths]
  (let [paths (remove #(str/includes? % "$") paths)]
    (or (some source-file? paths)
        (some source-tree? paths)
        (and (recursive? head words)
             (every? #{"." "./"} paths)
             (some? ((:repo-root ctx) (:cwd ctx)))))))

(defn- grep-calls
  "A grep, egrep, rg, ag or ack that asks a code question: the carto question
   for its pattern, plus a read of each source file it names."
  [ctx {:keys [words] :as c}]
  (when-let [{:keys [pattern-flags value-flags]} (get lf/filter-programs (lex/head-of c))]
    (let [{:keys [operands flag-values]} (lf/split-argv (vec (rest words)) value-flags)
          by-flag  (some (fn [[f v]] (when (contains? pattern-flags f) v)) flag-values)
          pattern  (or by-flag (first operands))
          paths    (vec (if by-flag operands (rest operands)))]
      (when (and pattern (code-target? ctx (lex/head-of c) (rest words) paths))
        (into [(search-call ctx pattern)]
              (comp (filter source-file?)
                    (keep #(read-file-call ctx % nil nil)))
              paths)))))

(defn- glued-L
  "[start end file] of a `-L<a>,<b>:<file>` (or its value after `-L`), or nil."
  [v]
  (when-let [colon (and (string? v) (str/index-of v ":"))]
    (let [rng (subs v 0 colon) file (subs v (inc colon))]
      (when-let [comma (str/index-of rng ",")]
        (let [a (parse-pos (subs rng 0 comma)) b (parse-pos (subs rng (inc comma)))]
          (when (and a b (seq file)) [a b file]))))))

(defn- history-call [ctx dir args]
  (when-let [root (root-of ctx dir)]
    (carto "carto history" (into [[:scope root]] args))))

(defn- git-calls
  "git log scoped by paths or -L, git blame, git show of a commit: the same
   question as `carto history`."
  [ctx {:keys [words]}]
  (when-let [{:git/keys [sub args dir]} (git/parse words)]
    (let [here  (or (some->> dir (absolute ctx)) (:cwd ctx))
          ctx   (assoc ctx :cwd here)
          after (second (split-with #(not= "--" %) args))
          paths (vec (keep #(absolute ctx %) (rest after)))
          limit (some #(when (and (flag? %) (parse-pos (subs % 1))) (parse-pos (subs % 1))) args)
          lval  (or (some #(when (and (str/starts-with? % "-L") (> (count %) 2)) (subs % 2)) args)
                    (second (drop-while #(not= "-L" %) args)))]
      (case sub
        ("log" "whatchanged")
        (cond
          (glued-L lval) (let [[a b f] (glued-L lval)]
                           [(history-call ctx here [[:file (absolute ctx f)] [:start-line a] [:end-line b]])])
          (seq paths)    [(history-call ctx here (cond-> [[:paths paths]] limit (conj [:limit limit])))]
          :else          [(history-call ctx here (cond-> [] limit (conj [:limit limit])))])

        ("blame" "annotate")
        (let [file (last (remove flag? (remove #(= lval %) args)))
              [a b] (when lval (let [i (str/index-of lval ",")]
                                 (when i [(parse-pos (subs lval 0 i)) (parse-pos (subs lval (inc i)))])))]
          (when file
            [(history-call ctx here (cond-> [[:file (absolute ctx file)]]
                                      (and a b) (conj [:start-line a] [:end-line b])))]))

        "show"
        (when-let [commit (first (remove flag? args))]
          [(history-call ctx here [[:commit commit]])])

        nil))))

(defn- listing-calls
  "A listing piped into a filter: a glob of each listed directory for the
   filter's literal, which is what the pipe was asking."
  [ctx pipeline]
  (let [fed (lf/feeds pipeline)]
    (when (seq fed)
      (let [filt    (last (filter lf/reads-pipe? pipeline))
            {:keys [pattern-flags value-flags]} (get lf/filter-programs (lex/head-of filt))
            {:keys [operands flag-values]} (lf/split-argv (vec (rest (:words filt))) value-flags)
            needles (or (seq (keep (fn [[f v]] (when (contains? pattern-flags f) v)) flag-values))
                        (take 1 operands))]
        (for [l fed dir (lf/targets-of ctx l) n needles :when (identifier? n)]
          {:call/tool "mcp__hive__fs" :call/command "glob"
           :call/args [[:path dir] [:pattern (str "**/*" n "*")]]})))))

(def ^:private native-read-tools #{"Read" "mcp__emacs__read_file"})

(defn- native-calls
  "The harness's own Read and Grep tools."
  [ctx tool input]
  (cond
    (contains? native-read-tools tool)
    (let [file (or (:file_path input) (get input "file_path"))
          off  (or (:offset input) (get input "offset"))
          lim  (or (:limit input) (get input "limit"))
          off  (if (string? off) (parse-pos off) off)
          lim  (if (string? lim) (parse-pos lim) lim)]
      (when (string? file)
        [(read-file-call ctx file off (when (and off lim) (+ off lim -1)))]))

    (= "Grep" tool)
    (let [pattern (or (:pattern input) (get input "pattern"))
          path    (or (:path input) (get input "path"))]
      (when (string? pattern)
        (cond-> [(search-call ctx pattern)]
          (string? path) (conj (read-file-call ctx path nil nil)))))

    :else nil))

(defn- reads-files
  "The commands of `pipeline` that do not read the pipe: the first, and any
   later filter that names files of its own. A grep fed by `ps aux` is
   filtering a program's output, not asking a code question."
  [pipeline]
  (keep-indexed (fn [i c] (when (or (zero? i) (not (lf/reads-pipe? c))) c)) pipeline))

(defn shell-calls
  "Every Call that answers what shell `command`, run in `ctx`, asked. A `cd`
   moves the directory later commands are read in."
  [ctx command]
  (if-not (string? command)
    []
    (into []
          (mapcat (fn [{pctx :ctx pipeline :pipeline}]
                    (let [pctx (merge ctx pctx)]
                      (concat (listing-calls pctx pipeline)
                              (mapcat #(concat (range-print-calls pctx %)
                                               (file-print-calls pctx %)
                                               (git-calls pctx %))
                                      pipeline)
                              (when (empty? (lf/feeds pipeline))
                                (mapcat #(grep-calls pctx %) (reads-files pipeline)))))))
          (lf/walk ctx (lf/steps (lex/lex command))))))

(defn suggestions
  "The Calls that answer what `event` asked, in `ctx`, at most `max-calls`,
   each once. Pure over `ctx`'s repo-root function."
  [ctx event]
  (let [tool  (:tool/name event)
        input (:tool/input event)
        calls (or (native-calls ctx tool input)
                  (shell-calls ctx (gm/command-of event)))]
    (into [] (comp (remove nil?) (distinct) (take max-calls)) calls)))

(m/=> suggestions [:=> [:cat Ctx :map] [:vector Call]])

(defn- render-arg [v]
  (cond (string? v)     (pr-str v)
        (sequential? v) (str "[" (str/join " " (map pr-str v)) "]")
        :else           (str v)))

(defn render
  "One Call as a line an agent can copy."
  [{:call/keys [tool command args]}]
  (str tool " command=" (pr-str command)
       (apply str (map (fn [[k v]] (str " " (name k) "=" (render-arg v))) args))))

(m/=> render [:=> [:cat Call] :string])

(defn detail
  "The text a refusal appends for `calls`, or nil when there are none."
  [calls]
  (when (seq calls)
    (str "Run instead (it answers the same question in this repository):\n"
         (str/join "\n" (map #(str "  " (render %)) calls)))))

(m/=> detail [:=> [:cat [:sequential Call]] [:maybe :string]])

;;; ===========================================================================
;;; Boundary
;;; ===========================================================================

(defn repo-root-of
  "The nearest directory at or above absolute `path` that holds `.git`, or nil."
  [path]
  (when (and (string? path) (str/starts-with? path "/"))
    (loop [f (java.io.File. ^String path)]
      (cond
        (nil? f)                                  nil
        (.exists (java.io.File. f ".git"))        (str f)
        :else                                     (recur (.getParentFile f))))))

(def ^:dynamic *repo-root*
  "Port: (absolute-path) -> repository root or nil, read per call."
  repo-root-of)

(defn ctx-of
  "The Ctx `event` ran in: hive bash's working_directory wins over the cwd."
  [event]
  {:cwd       (or (get-in event [:tool/input :working_directory]) (:cwd event))
   :home      (or (System/getProperty "user.home") "/")
   :repo-root *repo-root*})

(defn enrich
  "Attach the suggested calls to every carto-first rule this event could
   trip, under `[:guard/details rule-id]`; a detail another enricher already
   put there is kept. The event is returned unchanged when nothing applies or
   anything throws."
  [event]
  (r/guard Exception event
    (if-let [d (detail (suggestions (ctx-of event) event))]
      (reduce (fn [e rid] (update-in e [:guard/details rid] #(or % d))) event redirect-rule-ids)
      event)))

(def enricher-key ::carto-redirect)

(defn register!
  "Register `enrich` with the guard addon. The addon is resolved, not
   required: loading this namespace must not depend on it. Returns the key,
   or nil when the addon cannot be resolved."
  []
  (when-let [register (r/rescue nil (requiring-resolve 'hive-knowledge.guard.addon/register-enricher!))]
    (register enricher-key #'enrich)))
