;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.test-jvm
  "`:pred/uncapped-test-jvm`: a shell command that launches a test JVM through
   the Clojure CLI with no explicit heap ceiling.

   Why: a `clojure -M:test-unit` with no `-J-Xmx` grows to the JVM's default
   ceiling (a quarter of host RAM), and on the shared host that is the sum no
   per-process flag can see. Incident 20261017165931-758f5f41: a 14.5 GB test
   JVM took the 12 GB hive-mcp down. an earlier design decision: an -Xmx is
   a reservation, so the ceiling must be named, and named small.

   A segment is a launch when ANY of its tokens is `clojure` or `clj` (any
   directory) and a later token is `-M`, `-X` or `-A` followed by an alias list
   holding an alias that starts with `test` (`-M:test`, `-M:test-unit`,
   `-X:dev:test`). Wrappers are not parsed: `timeout -s KILL 60`, `flock -w
   1700 lock`, `env FOO=1`, `taskset -c 0-3`, `sudo`, `xargs` and the like
   all leave the launcher token in the segment, and every launcher token is
   tried. A `sh`/`bash`/... `-c` payload anywhere in the segment is unpacked
   and checked the same way. A segment headed by echo/printf/grep/rg/cat/...
   (`mention-heads`) is text, not a launch.
   It is CAPPED when a token between the launcher and the alias starts with
   `-J-Xmx`, or the JVM's environment carries `-Xmx` in `JAVA_TOOL_OPTIONS` /
   `JDK_JAVA_OPTIONS` / `_JAVA_OPTIONS` / `JAVA_OPTS`. That environment is: a
   NAME=value anywhere before the launcher in its segment (bare prefix or
   `env` argument); an `export NAME=value` / `declare -x` (or `export NAME` of
   a variable set earlier) in an EARLIER segment of the same command line; and,
   for a shell `-c` payload or a heredoc fed to a shell, whatever the shell
   itself was started with. A bare `NAME=value;` segment is NOT a cap: bash
   keeps it as a shell variable and does not pass it to the JVM. `hive-clj`
   injects its own cap and is not matched.

   Before tokenizing, backslash-newline continuations are joined (one command
   across lines is one segment) and heredocs are read. A `<<` counts only
   outside quotes, `$((...))` and comments. A heredoc body is TEXT, and
   dropped, only when its consumer is on a closed allowlist of text sinks:
   `cat`/`tee` (to stdout, or to a file that is not a script and is not
   named again in the command), `git commit`/`tag`/`notes` with `-F -`, `gh`
   with `--body-file -`/`-F -`, and nothing but cat/tee/head/grep/... after
   it in the pipeline. Every other body is checked as commands: fed to a
   stdin shell anywhere in its pipeline (`bash -euo pipefail <<EOF`, `cat
   <<EOF | bash -s -- x`) it inherits that shell's environment.
   match.clj's shared tokenizer is not changed.

   Known miss: only the segments this predicate walks itself are judged. The
   engine's segment expanders (hive-guard.script) are not consulted, so an
   uncapped launch inside a script FILE (`bash t.sh`), an `eval` string, a
   `$(...)` or a `find -exec` is NOT detected. Their segments carry no
   inherited env and tokenize differently, and judging them re-flagged capped
   launches; for a mistake-catching warn guard a quiet miss there beats a
   false warning on every capped run.

   Match spec:

     {:match/pred :pred/uncapped-test-jvm}
         matches every uncapped launch (the warn rule)

     {:match/pred :pred/uncapped-test-jvm
      :match/mem-available-below-mb 8192}
         also requires MemAvailable below that many MB (the deny rule)

   Total: no command, an unreadable /proc/meminfo and an unparseable line each
   match nothing rather than throwing. Reading memory is the one effect, kept
   at the boundary and injected into the pure `judge`."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Pure
;;; ---------------------------------------------------------------------------

(def launcher-heads
  "Basenames of the Clojure CLI launchers."
  #{"clojure" "clj"})

(def heap-env-names
  "Assignments whose value reaches the launched JVM's options. Read from any
   NAME=value before the launcher token: a bare prefix or an `env` argument."
  #{"JAVA_TOOL_OPTIONS" "JDK_JAVA_OPTIONS" "_JAVA_OPTIONS" "JAVA_OPTS"})

(defn- basename
  "Last path component of a command token, with any `(` or `{` the tokenizer
   left attached in front and any `)` behind stripped: `(clojure` of
   `(clojure -M:test 2>&1) | tail` is the launcher `clojure`. Total: a token
   with no component (`/`, `//`, as in `bwrap --dev-bind / /`) and a nil
   token are \"\", never nil (a nil here threw an NPE that failed the deny
   rule closed, an earlier bug report)."
  [s]
  (-> (or (peek (str/split (str s) #"/")) "")
      (str/replace #"^[({]+" "")
      (str/replace #"\)+$" "")))

(defn tokenize
  "Split `s` into segments of tokens exactly as `hive-guard.core.match/tokenize`
   does (a segment ends at `;`, `|`, `&` or a newline, a quoted span never
   splits, quotes are stripped, a backslash is an ordinary character), in
   linear time. The engine's tokenizer grows each token with `str`, which is
   quadratic in the longest word: one 64 KB word with no space (minified JSON,
   base64) costs seconds there. Every tokenization this predicate does goes
   through here; a property test holds the two equal."
  [s]
  (if (or (not (string? s)) (str/blank? s))
    []
    (let [^String s s
          n    (.length s)
          sb   (StringBuilder.)
          toks (java.util.ArrayList.)
          segs (java.util.ArrayList.)
          flush-tok (fn []
                      (when (pos? (.length sb))
                        (.add toks (.toString sb))
                        (.setLength sb 0)))
          flush-seg (fn []
                      (flush-tok)
                      (when-not (.isEmpty toks)
                        (.add segs (vec toks))
                        (.clear toks)))]
      (loop [i 0 q (int 0)]
        (if (>= i n)
          (do (flush-seg) (vec segs))
          (let [c (.charAt s i)]
            (cond
              (not (zero? q)) (if (== (int c) q)
                                (recur (inc i) (int 0))
                                (do (.append sb c) (recur (inc i) q)))
              (or (= c \') (= c \")) (recur (inc i) (int c))
              (or (= c \;) (= c \|) (= c \&) (= c \newline))
              (do (flush-seg) (recur (inc i) q))
              (Character/isWhitespace c) (do (flush-tok) (recur (inc i) q))
              :else (do (.append sb c) (recur (inc i) q)))))))))

(m/=> tokenize [:=> [:cat :string] [:vector [:vector :string]]])

(defn- assignment?
  "A `NAME=value` token whose NAME is a shell variable name: `--foo=bar` and
   `a/b=c` are not assignments."
  [tok]
  (boolean (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" tok)))

(defn test-alias-token?
  "True for `-M:...`, `-X:...` or `-A:...` whose alias list holds an alias that
   starts with `test`."
  [tok]
  (boolean
   (when (and (string? tok)
              (some #(str/starts-with? tok %) ["-M:" "-X:" "-A:"]))
     (some #(str/starts-with? % "test")
           (rest (str/split tok #":"))))))

(m/=> test-alias-token? [:=> [:cat [:maybe :string]] :boolean])

(def mention-heads
  "Segment heads whose arguments are text, not a command to run:
   `echo clojure -M:test` and `grep clojure deps.edn` launch nothing. A segment
   with one of these heads (after any leading NAME=value) is never a launch.
   Wrappers that DO run a command (timeout, env, flock, sudo, xargs, ...) are
   deliberately not listed anywhere: every launcher token in a segment is tried."
  #{"echo" "printf" "grep" "egrep" "fgrep" "rg" "ag" "cat" "less" "more" "head"
    "tail" "man" "which" "whereis" "type" "pgrep" "pkill"})

(def shell-heads
  "Shells whose `-c` payload is itself a command line."
  #{"sh" "bash" "zsh" "dash" "ash" "ksh"})

(def ^:private max-shell-depth
  "How deep `sh -c 'bash -c ...'` nesting is unpacked. Bounds the recursion."
  4)

(defn- mention-segment?
  "True when `segment`'s head, after any leading NAME=value, is a `mention-heads`
   command. A lone `(` or `{` opening a subshell or group is skipped first."
  [segment]
  (let [head (first (drop-while #(or (assignment? %) (contains? #{"(" "{"} %)) segment))]
    (boolean (and head (contains? mention-heads (basename head))))))

(defn- command-flag?
  "A shell option cluster that carries `c`: `-c`, `-lc`, `-ec`, `-xec`."
  [tok]
  (boolean (re-matches #"-[a-zA-Z]*c[a-zA-Z]*" tok)))

(defn- value-option?
  "A shell option that takes the NEXT token as its value: `-o pipefail`,
   `+O extglob`, or a cluster ending in o or O (`-euo pipefail`)."
  [tok]
  (boolean (re-matches #"[-+][a-zA-Z]*[oO]" tok)))

(def ^:private max-shell-option-tokens
  "How many tokens after a shell `shell-options` reads looking for `-c`. Real
   option runs (`-O extglob -o pipefail -ec`) are a handful of tokens."
  16)

(defn- shell-options
  "The option tokens right after a shell, as `[flags n]`: `flags` are the
   option clusters (values excluded) and `n` how many tokens they span. An
   option that takes a value (`value-option?`) consumes the token after it,
   so `bash -euo pipefail -c '...'` reaches its `-c`. The scan stops at the
   first token that is neither an option nor an option value, and after
   `max-shell-option-tokens` tokens, so `bash -o bash -o ...` repeated stays
   linear instead of walking the rest of the line per shell token."
  [after]
  (loop [[tok & more :as toks] after flags [] n 0]
    (cond
      (or (nil? tok)
          (>= n max-shell-option-tokens)
          (not (or (str/starts-with? tok "-") (str/starts-with? tok "+"))))
      [flags n]

      (and (value-option? tok) (seq more))
      (recur (rest more) (conj flags tok) (+ n 2))

      :else (recur more (conj flags tok) (inc n)))))

(defn- shell-payloads
  "`[i payload]` for the `-c` payload of every shell token ANYWHERE in
   `segment` (`i` is the shell token's index), so `timeout 600 bash -c '...'`
   and `nohup sh -lc '...'` are unpacked like a bare `sh -c '...'` (match.clj
   only unpacks a shell in head position). Options before `-c` are read with
   their values (`shell-options`): `bash -o pipefail -c '...'`. A segment with
   no `-c` cluster at all has no payload and is not scanned per shell token."
  [segment]
  (when (some command-flag? segment)
    (keep (fn [[i tok]]
            (when (contains? shell-heads (basename tok))
              (let [after       (drop (inc i) segment)
                    [flags n]   (shell-options after)]
                (when (some command-flag? flags)
                  (when-let [payload (first (drop n after))]
                    [i payload])))))
          (map-indexed vector segment))))

;;; --- Environment --------------------------------------------------------
;;
;; An env is a map NAME -> value of what a launched child inherits. Two things
;; put a heap option there: an `export NAME=value` / `declare -x NAME=value`
;; segment earlier in the same command line (or an `export NAME` of a variable
;; set earlier), and a NAME=value prefix or `env` argument in the launching
;; segment itself. A bare `NAME=value` segment sets a shell variable that bash
;; does NOT pass to children, so on its own it is no cap and the launch after
;; it still matches; a later `export NAME` makes it one. A shell `-c` payload
;; and a heredoc fed to a shell inherit the env at the point the shell starts.

(defn- with-assignments
  "`env` with each NAME=value token of `assignments` applied in order."
  [env assignments]
  (reduce (fn [m a] (let [[k v] (str/split a #"=" 2)] (assoc m k v)))
          env assignments))

(defn- heap-env?
  "True when `env` carries `-Xmx` in a variable the JVM reads options from."
  [env]
  (boolean (some (fn [[k v]]
                   (and (contains? heap-env-names k)
                        (str/includes? (str v) "-Xmx")))
                 env)))

(defn- export-segment?
  [segment]
  (let [[head & args] (drop-while assignment? segment)]
    (boolean
     (or (= head "export")
         (and (contains? #{"declare" "typeset"} head)
              (some #(re-matches #"-[a-zA-Z]*x[a-zA-Z]*" %) args))))))

(defn- step-env
  "Shell state `{:vars shell-variables :exported child-env}` after `segment`.
   Each case touches only the names the segment itself names, so a walk over
   n segments is linear in n."
  [{:keys [vars exported] :as state} segment]
  (let [body (drop-while assignment? segment)]
    (cond
      (empty? body)
      (let [vars' (with-assignments vars segment)
            names (map #(first (str/split % #"=" 2)) segment)]
        {:vars     vars'
         :exported (into exported
                         (keep (fn [k] (when (contains? exported k) [k (vars' k)])))
                         names)})

      (export-segment? segment)
      (let [args  (remove #(str/starts-with? % "-") (rest body))
            vars' (with-assignments vars (filter assignment? args))
            names (map #(first (str/split % #"=" 2)) args)]
        {:vars     vars'
         :exported (into exported
                         (keep (fn [n] (when (contains? vars' n) [n (vars' n)])))
                         names)})

      (= "unset" (first body))
      {:vars     (apply dissoc vars (rest body))
       :exported (apply dissoc exported (rest body))}

      :else state)))

;;; --- Text the tokenizer cannot see --------------------------------------
;;
;; match/tokenize splits on newline and treats a backslash as an ordinary
;; character, so a heredoc body reads as commands and a backslash-newline
;; continuation splits one command in two. Both are undone here, before
;; tokenizing, for this predicate only; the shared tokenizer is untouched.

(defn join-continuations
  "Remove every backslash-newline, joining a continued command into one line.
   Bash keeps one inside single quotes; that rare case is joined too."
  [s]
  (str/replace s "\\\n" ""))

(m/=> join-continuations [:=> [:cat :string] :string])

(def ^:private heredoc-op
  "`<<WORD`, `<<-WORD`, `<<'WORD'`, `<<\"WORD\"`, `<<\\WORD`, matched with
   lookingAt at an unquoted `<<` that `scan-line` found (never `<<<`)."
  #"<<(-?)[ \t]*(?:'([^'\n]*)'|\"([^\"\n]*)\"|\\?([^\s;|&<>()'\"]+))")

(defn- terminator
  "Index of the first line at or after `j` that ends heredoc `op`, or nil."
  [lines j {:keys [tabs? delim]}]
  (some (fn [k]
          (when (= delim (cond-> (nth lines k) tabs? (str/replace #"^\t+" "")))
            k))
        (range j (count lines))))

(defn- scan-line
  "Lex one line of shell text starting in quoting context `stack` (a vector of
   :sq :dq :sub :bt :paren :arith, outermost first; [] is plain top level).
   Returns `{:ops [...] :seps [[start end kind] ...] :top #{i ...} :stack s}`:
   the heredoc operators outside single and double quotes (an op inside `$(...)`
   or backticks carries `:nested? true`), the top-level separators (`kind`
   :pipe for `|` and `|&`, :list for `;` `&&` `||` `&`), the top-level
   unquoted character positions, and the context at the end of the line.
   `<<` inside quotes, inside `$((...))` and after a `#` comment is not an
   operator; `<<<` is a here-string."
  [line stack]
  (let [n   (count line)
        at  (fn [i] (when (< i n) (.charAt ^String line i)))
        at? (fn [i s] (and (<= (+ i (count s)) n) (= s (subs line i (+ i (count s))))))]
    (loop [i 0 stack stack ops [] seps [] top #{}]
      (if (>= i n)
        {:ops ops :seps seps :top top :stack stack}
        (let [c   (at i)
              ctx (peek stack)
              top (if (empty? stack) (conj top i) top)]
          (case ctx
            :sq (recur (inc i) (if (= c \') (pop stack) stack) ops seps top)
            :arith (if (at? i "))")
                     (recur (+ i 2) (pop stack) ops seps top)
                     (recur (inc i) stack ops seps top))
            :dq (cond
                  (= c \\)        (recur (+ i 2) stack ops seps top)
                  (= c \")        (recur (inc i) (pop stack) ops seps top)
                  (at? i "$((")   (recur (+ i 3) (conj stack :arith) ops seps top)
                  (at? i "$(")    (recur (+ i 2) (conj stack :sub) ops seps top)
                  (= c \`)        (recur (inc i) (conj stack :bt) ops seps top)
                  :else           (recur (inc i) stack ops seps top))
            ;; unquoted: top level, $( ), ( ) or backticks
            (let [word-start? (or (zero? i) (re-matches #"[\s;|&()]" (str (at (dec i)))))]
              (cond
                (= c \\)  (recur (+ i 2) stack ops seps top)
                (= c \')  (recur (inc i) (conj stack :sq) ops seps top)
                (= c \")  (recur (inc i) (conj stack :dq) ops seps top)
                (and (= c \#) word-start?)
                {:ops ops :seps seps :top (disj top i) :stack stack}
                (at? i "$((") (recur (+ i 3) (conj stack :arith) ops seps top)
                (at? i "$(")  (recur (+ i 2) (conj stack :sub) ops seps top)
                (= c \`)  (recur (inc i) (if (= :bt ctx) (pop stack) (conj stack :bt)) ops seps top)
                (= c \()  (recur (inc i) (conj stack :paren) ops seps top)
                (= c \))  (recur (inc i) (if (#{:sub :paren} ctx) (pop stack) stack) ops seps top)
                (at? i "<<<") (recur (+ i 3) stack ops seps top)
                (at? i "<<")
                (let [m (doto (re-matcher heredoc-op line) (.region i n))]
                  (if (.lookingAt m)
                    (recur (.end m) stack
                           (conj ops {:start   i
                                      :end     (.end m)
                                      :tabs?   (= "-" (.group m 1))
                                      :delim   (or (.group m 2) (.group m 3) (.group m 4))
                                      :nested? (boolean (some #{:sub :bt} stack))})
                           seps top)
                    (recur (+ i 2) stack ops seps top)))
                (and (empty? stack) (or (at? i "&&") (at? i "||")))
                (recur (+ i 2) stack ops (conj seps [i (+ i 2) :list]) (conj top (inc i)))
                (and (empty? stack) (at? i "|&"))
                (recur (+ i 2) stack ops (conj seps [i (+ i 2) :pipe]) (conj top (inc i)))
                (and (empty? stack) (= c \|))
                (recur (inc i) stack ops (conj seps [i (inc i) :pipe]) top)
                (and (empty? stack) (#{\; \&} c)
                     ;; `2>&1` and `&>` are redirects, not separators
                     (not (and (= c \&) (or (= \> (at (dec i))) (= \> (at (inc i)))))))
                (recur (inc i) stack ops (conj seps [i (inc i) :list]) top)
                :else (recur (inc i) stack ops seps top)))))))))

(def text-sink-downstream
  "Heads that may follow a text sink in its pipeline without running the text:
   they print, count or store it. Anything else after the sink (a shell, an
   interpreter, xargs, an unknown command) makes the body a command."
  #{"cat" "tee" "head" "tail" "grep" "wc" "less" "sort" "uniq"})

(def ^:private run-file-names
  "Files whose contents are commands once written: a script or a build file."
  #"(?:.*\.(?:sh|bash|zsh|ksh|dash)|Makefile|makefile|GNUmakefile|justfile|Justfile)")

(defn- redirect-targets
  "Files `tokens` write to with `>` or `>>` (an `&N` duplication is no file)."
  [tokens]
  (keep (fn [[t nxt]]
          (when-let [[_ f] (re-matches #"\d*>>?\|?(.*)" t)]
            (let [f (if (str/blank? f) nxt f)]
              (when (and f (not (str/starts-with? f "&"))) f))))
        (partition-all 2 1 tokens)))

(def ^:private script-runners
  "Heads whose operands are files they run as commands. `.` counts only in
   head position (`find . -name x` runs nothing)."
  #{"sh" "bash" "zsh" "dash" "ash" "ksh" "source"})

(defn- runs-file?
  "True when `segment` (tokens) runs the file with basename `b`: `b` is the
   command head (after NAME=value and a plain `sudo`/`exec`/`nohup`/`command`
   /`time`/`env` prefix: `./run`, `/tmp/t.sh`, `sudo ./x`), an operand of a
   `script-runners` token anywhere in the segment (`bash run.sh`, `sudo sh
   -e x`, `source ~/bin/x`, `. x`), or redirected into one (`sh < x`). Naming
   the file anywhere else (`git add x`, `git commit -F x`, `cat x`) is not a
   run."
  [segment b]
  (let [body  (vec (drop-while #(or (assignment? %)
                                    (contains? #{"sudo" "exec" "nohup" "command" "time" "env"}
                                               (basename %)))
                               segment))
        is-b? #(= b (basename %))]
    (boolean
     (or (some-> (first body) is-b?)
         (and (= "." (first body)) (some-> (second body) is-b?))
         (some (fn [[i tok]]
                 (when (contains? script-runners (basename tok))
                   (some (fn [[t nxt]]
                           (cond
                             (= t "<")                 (some-> nxt is-b?)
                             (str/starts-with? t "<")  (is-b? (subs t 1))
                             (str/starts-with? t "-")  false
                             :else                     (is-b? t)))
                         (partition-all 2 1 (subvec body (inc i))))))
               (map-indexed vector body))))))

(defn- run-later?
  "True when file `f`, written by a heredoc sink, is a script or build file or
   is run by a segment of the command (`all-segments`, token vectors, or a
   delay of them forced only here), see `runs-file?`: its body is then a
   command."
  [f all-segments]
  (let [b (basename f)]
    (boolean (or (re-matches run-file-names b)
                 (some #(runs-file? % b) (force all-segments))))))

(defn- written-files
  "Files the command `head` (a basename) with `args` writes: its `>`/`>>`
   targets, plus the file arguments of `tee`."
  [head args]
  (concat (redirect-targets args)
          (when (= head "tee") (remove #(re-find #"^-|>" %) args))))

(defn- stdin-flag?
  "True when `tokens` hold `flag -` or `flag=-` for one of `flags`, or, for a
   short flag such as `-F`, the attached `-F-`."
  [tokens flags]
  (boolean (some (fn [[t nxt]]
                   (some #(or (and (= t %) (= nxt "-"))
                              (= t (str % "=-"))
                              (and (not (str/starts-with? % "--")) (= t (str % "-"))))
                         flags))
                 (partition-all 2 1 tokens))))

(def ^:private git-global-options-with-arg
  "git options before the subcommand that take the NEXT token as their value."
  #{"-C" "-c" "--git-dir" "--work-tree" "--namespace" "--config-env" "--super-prefix"})

(defn- git-subcommand
  "`[subcommand args]` of a git argv (`args` after `git`), past its global
   options (`-C dir`, `-c k=v`, `--git-dir=x`, `-P`, `--no-pager`, ...)."
  [args]
  (loop [[t & more :as ts] args]
    (cond
      (nil? t)                                  nil
      (contains? git-global-options-with-arg t) (recur (rest more))
      (str/starts-with? t "-")                  (recur more)
      :else                                     [t (vec more)])))

(defn- git-message-from-stdin?
  "True when git argv `args` is `commit`, `tag` or `notes` reading its message
   from stdin (`-F -`, `-F-`, `--file -`, `--file=-`)."
  [args]
  (let [[sub sub-args] (git-subcommand args)]
    (boolean (and (contains? #{"commit" "tag" "notes"} sub)
                  (stdin-flag? sub-args ["-F" "--file"])))))

(defn text-sink?
  "True when the heredoc owned by segment `owner` (tokens) is TEXT: the owner
   is on the closed allowlist of text sinks and every later command of its
   pipeline (`downstream`, token vectors) is in `text-sink-downstream` or is a
   git commit, tag or notes reading its message from stdin.
   The allowlist: `cat` and `tee` (to stdout or to files that are not run
   later, see `run-later?`), `git commit`, `git tag` and `git notes` reading
   the message with `-F -`, `-F-`, `--file -` or `--file=-` (git's global
   options such as `-C dir` and `-c k=v` may come before the subcommand), and
   `gh` with `--body-file -` or `-F -`. The files the downstream commands
   write must not be run later either, and no token of the pipeline may hold
   a process substitution (`>(bash)`, `<(...)`). Every other consumer,
   including a sink wrapped in sudo or env, is a command reader: a false
   positive costs a warning. An owner head that opens a subshell or group
   (`(cat <<'EOF' ...) | bash`) is never a sink: the group's output may reach
   a shell after the `)`. `all-segments` are the token vectors of the whole
   command, searched for a later run of a written file."
  [owner downstream all-segments]
  (let [[raw & args] (drop-while assignment? owner)
        head          (when-not (some->> raw (re-find #"^[({]"))
                        (some-> raw basename))
        sink?         (case head
                        ("cat" "tee")
                        (not-any? #(run-later? % all-segments) (written-files head args))
                        "git" (git-message-from-stdin? args)
                        "gh"  (stdin-flag? args ["--body-file" "-F"])
                        false)]
    (boolean
     (and sink?
          (not-any? #(re-find #"[<>]\(" %) (apply concat owner downstream))
          (every? (fn [seg]
                    (let [[h & as] (drop-while assignment? seg)
                          h        (some-> h basename)]
                      (or (and (= "git" h) (git-message-from-stdin? as))
                          (and (contains? text-sink-downstream h)
                               (not-any? #(run-later? % all-segments) (written-files h as))))))
                  downstream)))))

(def ^:private shell-word
  #"(?:^|(?<=[\s;|&(]))(?:[^\s;|&<>()'\"]*/)?(?:sh|bash|zsh|dash|ash|ksh)(?=[\s;|&<>)]|$)")

(m/=> text-sink? [:=> [:cat [:sequential :string] [:sequential [:sequential :string]] :any] :boolean])

(defn- feed-to-shell
  "`line` with ` -c key` inserted after the first top-level shell word in
   `[from to)` that has no `-c` of its own (`bash -euo pipefail`, `sudo bash
   -s -- x`, `bash 2>&1`), or nil when that span runs no stdin shell."
  [line top from to key]
  (let [m (doto (re-matcher shell-word line) (.region from to))]
    (loop []
      (when (.find m)
        (let [opts (take-while #(str/starts-with? % "-")
                               (str/split (str/triml (subs line (.end m))) #"\s+"))]
          (if (or (not (top (.start m))) (some command-flag? opts))
            (recur)
            (str (subs line 0 (.end m)) " -c " key (subs line (.end m)))))))))

(defn- op-pipeline
  "For heredoc `op` on a line with separators `seps`: `[seg-start seg-end
   pipeline-end]`, the bounds of the command owning it and of its pipeline."
  [line seps {:keys [start]}]
  (let [before  (filter #(<= (second %) start) seps)
        after   (filter #(>= (first %) start) seps)
        s0      (if (seq before) (second (last before)) 0)
        s1      (if (seq after) (first (first after)) (count line))
        p1      (or (some (fn [[a _ k]] (when (= k :list) a)) after) (count line))]
    [s0 s1 p1]))

(defn- blank-ranges
  "`line` with every `[start end)` of `ops` replaced by spaces, in one pass."
  [^String line ops]
  (let [sb (StringBuilder. line)]
    (doseq [{:keys [start end]} ops
            i (range start end)]
      (.setCharAt sb i \space))
    (str sb)))

(defn split-heredocs
  "`{:text t :bodies {key body}}`: `command` with every heredoc cut out of
   the command line. A heredoc operator is a `<<` outside quotes, `$((...))`
   and comments (see `scan-line`); `<<-` strips leading tabs from the
   terminator, a quoted delimiter is unquoted, and a heredoc with no
   terminator line runs to the end of the input.

   The body is TEXT and dropped only when its consumer is on the closed
   allowlist of `text-sink?` (cat, tee, git commit, tag or notes with -F -,
   gh with --body-file -) and the heredoc is not inside a command
   substitution. Every other body is a command, kept under `key`: when a
   shell in the owning pipeline reads stdin, that shell gets ` -c key` so the
   body inherits the shell's environment; otherwise `key` alone is the line
   after the operator line, and the body is checked there as its own command
   input (never inlined: an odd quote in a python or SQL body would swallow
   the lines after it).

   Cost: text with no `<<` is returned as is, unscanned and untokenized. The
   operators of a line are blanked in one pass, each distinct owning segment
   and pipeline is tokenized once per line, however many operators share it,
   and the whole command is tokenized at most once, only when a sink is
   judged. The number of operators is bounded by the caller
   (`max-heredoc-ops`)."
  [command]
  (if-not (str/includes? command "<<")
    {:text command :bodies {}}
    (let [lines        (vec (str/split command #"\n" -1))
          all-segments (delay (tokenize command))]
      (loop [i 0 stack [] out [] bodies {}]
        (if (>= i (count lines))
          {:text (str/join "\n" out) :bodies bodies}
          (let [line (nth lines i)
                {:keys [ops seps top] stack' :stack} (scan-line line stack)
                [ops nxt] (reduce (fn [[acc j] op]
                                    (let [k (terminator lines j op)
                                          e (or k (count lines))]
                                      [(conj acc (assoc op :body (str/join "\n" (subvec lines (min j e) e))))
                                       (if k (inc k) e)]))
                                  [[] (inc i)]
                                  ops)]
            (if (empty? ops)
              (recur (inc i) stack' (conj out line) bodies)
              (let [bare     (blank-ranges line ops)
                    sink-at  (memoize
                              (fn [s0 s1 p1]
                                (text-sink? (first (tokenize (subs bare s0 s1)))
                                            (tokenize (subs bare (min s1 p1) p1))
                                            all-segments)))
                    commands (remove (fn [op]
                                       (and (not (:nested? op))
                                            (apply sink-at (op-pipeline bare seps op))))
                                     ops)
                    body     (str/join "\n" (map :body commands))
                    key      (str "__HEREDOC_" (count bodies) "__")
                    fed      (some (fn [op]
                                     (let [[s0 _ p1] (op-pipeline bare seps op)]
                                       (feed-to-shell bare top s0 p1 key)))
                                   (distinct (map #(select-keys % [:start]) commands)))]
                (recur nxt stack'
                       (cond-> (conj out (or fed bare))
                         (and (seq commands) (not fed)) (conj key))
                       (cond-> bodies (seq commands) (assoc key body)))))))))))

(m/=> split-heredocs [:=> [:cat :string] [:map [:text :string] [:bodies [:map-of :string :string]]]])

;;; --- Launch -------------------------------------------------------------

;;; --- Bounds and the walked record ---------------------------------------

(def max-heredoc-ops
  "Past this many `<<` in one command, heredocs are not read (see
   `uncapped-command?`)."
  64)

(def max-command-chars
  "Past this many characters, heredocs are not read (see `uncapped-command?`)."
  65536)

(defn- oversize?
  [^String command]
  (or (> (count command) max-command-chars)
      (> (count (re-seq #"<<" command)) max-heredoc-ops)))

(defn uncapped-launch-at?
  "True when the launcher token at index `i` of `segment` starts an uncapped
   test launch. The tokens after it are the launcher's argv; a heap ceiling
   before the alias (`-J-Xmx1500m`, `-J-Xmx 1500m`, `-Xmx1500m`) caps it. `env`
   (default empty) is what the segment inherits; every NAME=value before the
   launcher (a bare prefix or an `env` argument, anywhere before) is applied on
   top and the result is checked for a heap option."
  ([segment i] (uncapped-launch-at? segment i {}))
  ([segment i env]
   (let [argv (drop (inc i) segment)
         opts (take-while (complement test-alias-token?) argv)]
     (boolean
      (and (some test-alias-token? argv)
           (not-any? #(or (str/starts-with? % "-J-Xmx") (str/starts-with? % "-Xmx")) opts)
           (not (heap-env? (with-assignments env (filter assignment? (take i segment))))))))))

(m/=> uncapped-launch-at? [:function
                             [:=> [:cat [:sequential :string] :int] :boolean]
                             [:=> [:cat [:sequential :string] :int :map] :boolean]])

(declare uncapped-line?)

(defn uncapped-launch?
  "True when one tokenized segment launches a test alias through `clojure`/`clj`
   without naming a heap ceiling. Only a `-J-Xmx` BEFORE the alias token counts:
   the CLI hands everything after `-M:alias` to main, not to the JVM.

   Wrappers that run another command (`timeout 1200 clojure -M:test` is still a
   test launch) are NOT enumerated with their argument grammars: EVERY token
   whose basename is a launcher is tried, so `timeout -s KILL 60 clojure ...`,
   `taskset -c 0-3 clj ...`, `flock -w 1700 lock clojure ...`, `env FOO=1
   clojure ...`, `sudo -u x clojure ...` and `xargs clojure ...` all count.
   This guard warns (and denies only on low RAM), so it errs toward matching.
   A segment headed by a `mention-heads` command is text and never matches. A
   shell `-c` payload anywhere in the segment is checked as a command line too,
   up to `max-shell-depth` levels, inheriting `env` plus the NAME=value tokens
   before the shell. A payload that names a key of `bodies` is that heredoc
   body (see `split-heredocs`)."
  ([segment] (uncapped-launch? segment {} 0 {}))
  ([segment depth] (uncapped-launch? segment {} depth {}))
  ([segment env depth bodies]
   (boolean
    (and (seq segment)
         (not (mention-segment? segment))
         (or (some (fn [[i tok]]
                     (and (contains? launcher-heads (basename tok))
                          (uncapped-launch-at? segment i env)))
                   (map-indexed vector segment))
             (and (< depth max-shell-depth)
                  (some (fn [[i payload]]
                          (uncapped-line? (get bodies payload payload)
                                          (with-assignments env (filter assignment? (take i segment)))
                                          (inc depth)
                                          bodies))
                        (shell-payloads segment))))))))

(m/=> uncapped-launch? [:function
                          [:=> [:cat [:sequential :string]] :boolean]
                          [:=> [:cat [:sequential :string] :map] :boolean]
                          [:=> [:cat [:sequential :string] :map :int] :boolean]
                          [:=> [:cat [:sequential :string] :map :int [:maybe [:map-of :string :string]]] :boolean]])

(defn- uncapped-line?
  "True when the command line `text`, run with inherited env `env`, holds an
   uncapped launch. Heredoc bodies are cut out first (those that are commands
   are kept in `bodies`), then segments are walked in order so an `export`
   reaches the segments after it. A segment that is just a body key is that
   body, checked as its own command input with the env exported so far, one
   level deeper. At `max-shell-depth` a body is no longer unpacked: its raw
   text is checked segment by segment with no env, which bounds the recursion
   and errs toward matching. A text past `oversize?` is not split for
   heredocs."
  [text env depth bodies]
  (let [{:keys [text] :as split} (if (oversize? text)
                                   {:text text :bodies {}}
                                   (split-heredocs text))
        bodies (merge bodies (:bodies split))
        segs   (tokenize text)]
    (loop [[seg & more] segs
           state        {:vars env :exported env}]
      (cond
        (nil? seg) false
        (and (= 1 (count seg)) (contains? bodies (first seg)))
        (or (let [body (get bodies (first seg))]
              (if (< depth max-shell-depth)
                (uncapped-line? body (:exported state) (inc depth) (dissoc bodies (first seg)))
                (boolean (some uncapped-launch? (tokenize body)))))
            (recur more state))
        (uncapped-launch? seg (:exported state) depth bodies) true
        :else (recur more (step-env state seg))))))

(defn uncapped-command?
  "True when any segment of `command` is an uncapped test launch: its own
   segments (backslash-newline continuations joined, heredoc text bodies
   dropped, `export`ed heap options carried forward) and those nested in a
   shell `-c` or a heredoc fed to a shell, with the env that shell inherits.

   The walk is this predicate's own: its `tokenize`, its own `-c` unpacking
   with env inheritance. The engine's `command-segments` and its registered
   segment expanders (script files, `eval`, `$(...)`, `find -exec`) are NOT
   consulted: their segments carry no env and tokenize differently, so they
   re-judged capped launches as uncapped. Known miss, accepted for this warn
   guard: an uncapped launch inside a script FILE (`bash t.sh`), an `eval`
   string, a `$(...)` or a `find -exec` is not detected.

   Bound: a command longer than `max-command-chars` or holding more than
   `max-heredoc-ops` `<<` skips the heredoc and environment reading and checks
   every line of the raw text as commands (heredoc bodies included, exports
   not carried). That direction errs toward MATCHING, as the rest of this
   warn guard does: a pathological input can cost a spurious warning, never a
   missed launch, and it answers in linear time. Each walked text is
   tokenized once, in linear time, at any size."
  [command]
  (boolean
   (when (and (string? command) (not (str/blank? command)))
     (let [joined (join-continuations command)]
       (if (oversize? joined)
         (boolean (some #(uncapped-launch? % {} 0 {}) (tokenize joined)))
         (uncapped-line? joined {} 0 {}))))))

(m/=> uncapped-command? [:=> [:cat :any] :boolean])

(defn parse-mem-available-mb
  "MemAvailable in MB from /proc/meminfo text, or nil."
  [text]
  (when (string? text)
    (some (fn [line]
            (when (str/starts-with? line "MemAvailable:")
              (some-> (subs line (count "MemAvailable:"))
                      str/trim
                      (str/split #"\s+")
                      first
                      parse-long
                      (quot 1024))))
          (str/split-lines text))))

(m/=> parse-mem-available-mb [:=> [:cat [:maybe :string]] [:maybe :int]])

(defn judge
  "Does `command` match the spec? `mem-mb` is the effect, injected so this stays
   pure: (fn [] -> available MB or nil). It is only consulted when the spec
   names a threshold, and an unknown reading matches nothing."
  [command match-spec mem-mb]
  (boolean
   (and (uncapped-command? command)
        (if-let [below (:match/mem-available-below-mb match-spec)]
          (when-let [avail (mem-mb)] (< avail below))
          true))))

(m/=> judge [:=> [:cat :any :map ifn?] :boolean])

;;; ---------------------------------------------------------------------------
;;; Boundary
;;; ---------------------------------------------------------------------------

(defn mem-available-mb
  "MemAvailable of this host in MB, or nil when /proc/meminfo cannot be read.
   Read with Files/readAllLines: a procfs file reports size 0, and a reader that
   trusts `available()` (babashka's slurp) fails on it with EINVAL."
  []
  (try (->> (java.nio.file.Files/readAllLines
             (java.nio.file.Paths/get "/proc/meminfo" (into-array String [])))
            (str/join "\n")
            parse-mem-available-mb)
       (catch Exception _unreadable nil)))

(m/=> mem-available-mb [:=> [:cat] [:maybe nat-int?]])

(defn- command-of [event]
  (let [in (:tool/input event)]
    (some #(let [v (get in %)] (when (string? v) v))
          [:command "command" :cmd "cmd"])))

(defn pred-uncapped-test-jvm
  "`:match/pred` implementation for `:pred/uncapped-test-jvm`."
  [event match-spec]
  (judge (command-of event) match-spec mem-available-mb))

(m/=> pred-uncapped-test-jvm [:=> [:cat :map :map] :boolean])

(def predicates
  "pred-key -> pred fn. The whole contribution, as data."
  {:pred/uncapped-test-jvm #'pred-uncapped-test-jvm})

(defn register-preds!
  "Register `predicates` with the open-core engine through its
   `register-pred!` seam. Idempotent. Returns the keys. Runs from a post-init
   hook ahead of the guard addon, and again when the namespace loads, so a
   rule naming the predicate is admitted at the first refresh."
  []
  (mapv (fn [[k f]] (gm/register-pred! k f) k) predicates))

(m/=> register-preds! [:=> [:cat] :any])

(register-preds!)
