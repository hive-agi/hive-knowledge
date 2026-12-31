;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.broad-kill
  "`:pred/broad-process-kill`: a shell command that kills processes by a name
   or pattern broad enough to take in the JVM / REPL stack of the shared host.

   an earlier bug report: lings stopped their own nREPL with
   `pkill -f \"nrepl.cmdline.*cider\"`, which also kills every other session's
   REPL and, on this host, the hive-mcp coordinator on 7910.

   The judgement is semantic, not a word list. A pattern is BROAD when, read as
   the regex the tool reads it as, it matches a canonical JVM command line
   (`java ... clojure.main -m nrepl.cmdline ... --port 7910`, `hive-mcp`,
   `clojure -M:nrepl`, a test runner) or a JVM process name (`java`). A pattern
   that cannot match any of them, because it names a port of its own, a
   worktree path or an unrelated program, is specific and passes.

   Judged forms:
     pkill [-f] PATTERN      killall NAME ...      (flags, signals, wrappers read)
     pkill -u USER           with no pattern: takes the user's JVMs too
     kill $(pgrep ...)       kill `pidof java`     kill $(ps | grep java | ...)
     pgrep ... | xargs kill  ps | grep ... | xargs kill
     any of the above inside sudo/env/timeout/nohup, `sh -c`, a heredoc fed to
     a shell, or any `$( )` / backtick substitution.

   Passes: `kill 12345`, `fuser -k 7963/tcp`, `kill $(cat .nrepl.pid)`,
   `pkill -f 7963`, `pkill -f 'nrepl.*--port 7963'`, `pkill -F pidfile`,
   `pkill -P 12345`, `killall firefox`, and text that only mentions a kill
   (`echo 'pkill -f java'`, a commit message).

   A pattern the shell expands at run time (`pkill -f \"$PAT\"`) cannot be read
   and counts as broad.

   Known misses: a kill inside a script FILE or an `eval` string; a PID list
   built from a name pattern by a program other than pgrep, pidof, grep or rg.
   Total: no command, or text that does not lex, matches nothing."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.shell-lex :as lex]
            [malli.core :as m]))

;;; ---------------------------------------------------------------------------
;;; Data
;;; ---------------------------------------------------------------------------

(def stack-lines
  "Canonical command lines of the JVM / REPL stack a broad kill would reach."
  ["/usr/lib/jvm/java-21-openjdk/bin/java -Dclojure.basis=/home/u/.cache/basis -cp src:test:/home/u/.m2/repository/org/clojure/clojure/1.12.0/clojure-1.12.0.jar clojure.main -m nrepl.cmdline --middleware [cider.nrepl/cider-middleware] --port 7910 --bind 127.0.0.1"
   "java -cp src clojure.main -m nrepl.cmdline --middleware [cider.nrepl/cider-middleware] --port 0"
   "java -cp src clojure.main -m nrepl.cmdline --port 0"
   "java -cp src clojure.main -m nrepl.cmdline --port 7910"
   "java -cp src clojure.main -m nrepl.cmdline --bind 127.0.0.1 --port 0"
   "java -jar /home/u/hive-mcp/target/hive-mcp.jar"
   "java -cp test:src clojure.main -m kaocha.runner"
   "java -cp test:src clojure.main -m cognitect.test-runner"
   "java -cp lein-standalone.jar clojure.main -m leiningen.core.main repl :headless"
   "clojure -M:nrepl"
   "clj -M:test"])

(def stack-comms
  "Process names (and bare words) of the stack."
  #{"java" "clojure" "clj" "lein" "nrepl" "cider" "hive-mcp" "kaocha"})

(def wrapper-arg-options
  "Wrapper heads -> options that take the next word as a value."
  {"sudo"    #{"-u" "-g" "-C" "-h" "-p" "-r" "-t" "-U"}
   "doas"    #{"-u" "-C"}
   "timeout" #{"-s" "-k"}
   "nice"    #{"-n"}
   "ionice"  #{"-c" "-n" "-p"}
   "env"     #{"-u" "-C" "-S"}
   "nohup"   #{}
   "exec"    #{"-a"}
   "command" #{}
   "time"    #{}
   "setsid"  #{}
   "stdbuf"  #{"-i" "-o" "-e"}})

(def shell-heads #{"sh" "bash" "zsh" "dash" "ash" "ksh"})

(def ^:private max-depth 4)

(defn- assignment? [tok] (boolean (re-matches #"[A-Za-z_][A-Za-z0-9_]*=.*" (str tok))))

(defn- skip-wrapper-options
  "`r` without the options (and their values) a wrapper takes, up to its command."
  [valued r]
  (loop [r (vec r)]
    (let [t (first r)]
      (cond
        (nil? t) r
        (and (contains? valued t) (seq (rest r))) (recur (subvec r 2))
        (str/starts-with? t "-") (recur (subvec r 1))
        (assignment? t) (recur (subvec r 1))
        :else r))))

(defn- strip-wrappers
  "`words` without leading NAME=value, wrapper heads and their options."
  [words]
  (loop [ws (vec words)]
    (let [h (some-> (first ws) lex/basename)]
      (cond
        (empty? ws) []
        (assignment? (first ws)) (recur (subvec ws 1))
        (contains? wrapper-arg-options h)
        (let [r (skip-wrapper-options (wrapper-arg-options h) (subvec ws 1))
              r (if (and (= "timeout" h) (seq r)) (subvec r 1) r)]
          (recur r))
        :else ws))))

;;; ---------------------------------------------------------------------------
;;; Patterns
;;; ---------------------------------------------------------------------------

(defn- dynamic? [p]
  (boolean (re-find #"\$[A-Za-z_{(]|`" (str p))))

(defn- compile-pattern
  "The regex `p` reads as; a source that does not parse is read literally."
  [p icase?]
  (let [flags (if icase? java.util.regex.Pattern/CASE_INSENSITIVE 0)]
    (try (java.util.regex.Pattern/compile (str p) flags)
         (catch java.util.regex.PatternSyntaxException _
           (java.util.regex.Pattern/compile (java.util.regex.Pattern/quote (str p)) flags)))))

(defn pattern-broad?
  "True when pattern source `p` would select the JVM / REPL stack. `full?`: it is
   matched against whole command lines (pkill -f); else against process names.
   `exact?`: the whole name or line must match (-x). Pure, total."
  [p {:keys [full? exact? icase?]}]
  (boolean
   (cond
     (not (string? p)) false
     (dynamic? p)      true
     :else
     (let [re   (compile-pattern p icase?)
           hit? (fn [s] (if exact? (.matches (.matcher re s)) (.find (.matcher re s))))]
       (if full?
         (some hit? stack-lines)
         (some hit? stack-comms))))))

(m/=> pattern-broad? [:=> [:cat :any :map] :boolean])

;;; ---------------------------------------------------------------------------
;;; pkill / pgrep / killall / pidof argv
;;; ---------------------------------------------------------------------------

(def ^:private selector-flags #{\u \U \g \G \t})
(def ^:private value-short #{\u \U \g \G \t \s \P \F \T})
(def ^:private long-value
  #{"--signal" "--euid" "--uid" "--pgroup" "--group" "--parent" "--session"
    "--terminal" "--pidfile" "--ns" "--nslist" "--older" "--newer"})
(def ^:private long-selector #{"--euid" "--uid" "--pgroup" "--group" "--terminal" "--session"})

(defn- long-option [st nm]
  (case nm
    "--full"        (assoc st :full? true)
    "--exact"       (assoc st :exact? true)
    "--ignore-case" (assoc st :icase? true)
    "--inverse"     (assoc st :invert? true)
    "--pidfile"     (assoc st :bounded? true)
    "--parent"      (assoc st :bounded? true)
    (cond-> st (contains? long-selector nm) (assoc :selector? true))))

(defn- short-options [st chars]
  (cond-> st
    (some #{\f} chars) (assoc :full? true)
    (some #{\x} chars) (assoc :exact? true)
    (some #{\i} chars) (assoc :icase? true)
    (some #{\v} chars) (assoc :invert? true)
    (some selector-flags chars) (assoc :selector? true)
    (some #{\F \P} chars) (assoc :bounded? true)))

(defn parse-pkill
  "The reading of a pkill/pgrep argument list: {:pattern .. :full? :exact?
   :icase? :invert? :selector? :bounded?}. `selector?` is a user/group/terminal
   selection, `bounded?` a pidfile or parent selection. Pure."
  [args]
  (loop [[a & more] args st {:pattern nil}]
    (cond
      (nil? a) st
      (= "--" a) (cond-> st (and (nil? (:pattern st)) (seq more)) (assoc :pattern (first more)))
      (str/starts-with? a "--")
      (let [[nm v] (str/split a #"=" 2)
            takes? (and (contains? long-value nm) (nil? v))]
        (recur (if takes? (rest more) more) (long-option st nm)))
      (re-matches #"-\d+" a) (recur more st)
      (re-matches #"-[A-Za-z]+" a)
      (let [chars (seq (subs a 1))]
        (recur (if (some value-short chars) (rest more) more) (short-options st chars)))
      :else
      (recur more (cond-> st (nil? (:pattern st)) (assoc :pattern a))))))

(m/=> parse-pkill [:=> [:cat [:sequential :string]] :map])

(defn- pkill-broad? [args]
  (let [{:keys [pattern full? exact? icase? selector? bounded?]} (parse-pkill args)]
    (cond
      pattern   (pattern-broad? pattern {:full? full? :exact? exact? :icase? icase?})
      bounded?  false
      selector? true
      :else     false)))

(defn- operands
  "Non-option words of killall/pidof `args`, skipping the values of `valued`."
  [args valued]
  (loop [[a & more] args out []]
    (cond
      (nil? a) out
      (contains? valued a) (recur (rest more) out)
      (str/starts-with? a "-") (recur more out)
      :else (recur more (conj out a)))))

(defn- killall-broad? [args]
  (let [regex?  (some #(re-matches #"-[a-zA-Z]*r[a-zA-Z]*|--regexp" %) args)
        icase?  (some #{"-I" "--ignore-case"} args)
        user?   (some #{"-u" "--user"} args)
        names   (operands args #{"-s" "--signal" "-u" "--user" "-y" "--younger-than"
                                 "-o" "--older-than" "-Z" "--context"})]
    (boolean
     (or (and (empty? names) user?)
         (some (fn [n] (if regex?
                         (pattern-broad? n {:full? false :icase? icase?})
                         (or (contains? stack-comms (str/lower-case n))
                             (dynamic? n))))
               names)))))

(defn- pidof-broad? [args]
  (boolean (some #(or (contains? stack-comms (str/lower-case %)) (dynamic? %))
                 (operands args #{"-o" "-d"}))))

(defn- grep-pattern [args]
  (loop [[a & more] args]
    (cond (nil? a) nil
          (= "-e" a) (first more)
          (contains? #{"-m" "-A" "-B" "-C" "-f"} a) (recur (rest more))
          (str/starts-with? a "-") (recur more)
          :else a)))

(defn- grep-broad?
  "A grep selecting by a pattern that reads a stack command line."
  [args]
  (let [flag? (fn [c] (some #(re-matches (re-pattern (str "-[a-zA-Z]*" c "[a-zA-Z]*")) %) args))
        pat   (grep-pattern args)]
    (boolean
     (and pat (not (flag? "v"))
          (pattern-broad? (if (flag? "F") (java.util.regex.Pattern/quote pat) pat)
                          {:full? true :icase? (boolean (flag? "i"))})))))

(defn- selector-words-broad?
  "True when the command `words` SELECTS broadly: pgrep, pidof or a grep."
  [words]
  (let [ws   (strip-wrappers words)
        head (some-> (first ws) lex/basename)
        args (rest ws)]
    (case head
      "pgrep" (pkill-broad? args)
      "pidof" (pidof-broad? args)
      ("grep" "egrep" "fgrep" "rg") (grep-broad? args)
      false)))

;;; ---------------------------------------------------------------------------
;;; Command text
;;; ---------------------------------------------------------------------------

(defn substitutions
  "The inner texts of the `$( )` and backtick substitutions in `word`. Pure."
  [^String word]
  (let [n (count word)]
    (loop [i 0 out []]
      (cond
        (>= i n) out
        (and (= \$ (.charAt word i)) (< (inc i) n) (= \( (.charAt word (inc i))))
        (let [end (loop [j (+ i 2) depth 1]
                    (cond (>= j n) n
                          (= \( (.charAt word j)) (recur (inc j) (inc depth))
                          (= \) (.charAt word j)) (if (= 1 depth) j (recur (inc j) (dec depth)))
                          :else (recur (inc j) depth)))]
          (recur (inc end) (conj out (subs word (+ i 2) (min end n)))))
        (= \` (.charAt word i))
        (let [end (or (str/index-of word "`" (inc i)) n)]
          (recur (inc end) (conj out (subs word (inc i) (min end n)))))
        :else (recur (inc i) out)))))

(m/=> substitutions [:=> [:cat :string] [:vector :string]])

(declare judge-text)

(defn- selector-text-broad?
  "True when text `s` (the inside of a substitution) selects broadly."
  [s]
  (boolean (some (fn [pl] (some #(selector-words-broad? (:words %)) pl))
                 (lex/pipelines (lex/lex s)))))

(defn- shell-payloads
  "Texts a shell command `words` runs: its `-c` payload."
  [words]
  (let [args (vec (rest words))]
    (when-let [i (some (fn [[i t]] (when (re-matches #"-[a-zA-Z]*c[a-zA-Z]*" t) i))
                       (map-indexed vector args))]
      (when-let [p (nth args (inc i) nil)] [p]))))

(defn- cmd-broad?
  "True when lexed command `c` kills broadly. `depth` bounds nested text."
  [{:keys [words heredocs]} depth]
  (let [ws   (strip-wrappers words)
        head (some-> (first ws) lex/basename)
        args (vec (rest ws))
        deeper (fn [texts] (some #(judge-text % (inc depth)) texts))]
    (boolean
     (or (case head
           "pkill"   (pkill-broad? args)
           "killall" (killall-broad? args)
           "kill"    (some (fn [w] (some selector-text-broad? (substitutions w))) args)
           nil)
         (and (contains? shell-heads head)
              (< depth max-depth)
              (or (deeper (shell-payloads ws))
                  (deeper (remove str/blank? heredocs))))
         (and (< depth max-depth)
              (some (fn [w] (deeper (substitutions w))) words))))))

(defn- xargs-kill? [words]
  (let [ws (strip-wrappers words)]
    (and (= "xargs" (some-> (first ws) lex/basename))
         (some #(contains? #{"kill" "pkill" "killall"} (lex/basename %)) (rest ws)))))

(defn- pipeline-broad? [pl depth]
  (boolean
   (or (some #(cmd-broad? % depth) pl)
       (some (fn [[i c]]
               (and (xargs-kill? (:words c))
                    (some #(selector-words-broad? (:words %)) (subvec pl 0 i))))
             (map-indexed vector pl)))))

(defn judge-text
  "True when shell text `s` holds a broad process kill. Pure, total."
  ([s] (judge-text s 0))
  ([s depth]
   (boolean
    (when (and (string? s) (not (str/blank? s)))
      (try (some #(pipeline-broad? % depth) (lex/pipelines (lex/lex s)))
           (catch Exception _ false))))))

(m/=> judge-text [:function [:=> [:cat :any] :boolean] [:=> [:cat :any :int] :boolean]])

(defn pred-broad-process-kill
  "`:pred/broad-process-kill`: see the namespace docstring. Takes no match spec."
  [event _match-spec]
  (judge-text (gm/command-of event)))

(m/=> pred-broad-process-kill [:=> [:cat :any :any] :boolean])

(def predicates
  {:pred/broad-process-kill #'pred-broad-process-kill})

(defn register-preds!
  "Register `predicates` with the engine. Idempotent. Returns the keys."
  []
  (mapv (fn [[k f]] (gm/register-pred! k f) k) predicates))

(m/=> register-preds! [:=> [:cat] [:vector :keyword]])

(register-preds!)
