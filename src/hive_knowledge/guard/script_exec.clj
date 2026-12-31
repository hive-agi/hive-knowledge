;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.script-exec
  "The local script files a shell command executes, read so a rule can judge
   what they run as well as the command text.

     :pred/argv-match-scripts   `:match/argv` is invoked by the command, OR by
                                the text of a script file the command runs.

   A segment executes a script when its head is a path (`./x.sh`, `bin/x`,
   `/abs/x`) or a shell given a file operand (`bash x.sh`, `sh -e x.sh`,
   `source x.sh`, `. x.sh`). Leading `NAME=v` assignments and `sudo`, `env`,
   `time`, `nohup` are skipped; a `cd DIR` earlier in the command moves the
   directory later relative paths resolve against. `bash -c` is not a file
   operand: its payload is already a nested segment of the command.

   One level deep: a script's own scripts are not followed. A file is read
   only when it is a regular, readable file of at most `max-script-bytes`
   holding no NUL byte, so a binary on a path is never judged. A text file
   with no `#!` still counts: the shell runs it with sh. Everything else is
   not a script and is not judged. Total: an unreadable file, a malformed
   event or any reading error is no script, never an exception. A malformed
   `:match/argv` pattern still throws from `argv-match?`, so the engine fails
   such a rule closed."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]))

(def max-script-bytes
  "Largest script file read, in bytes."
  (* 64 1024))

(def ^:private shells #{"bash" "sh" "zsh" "dash" "ksh" "source" "."})

(def ^:private wrappers #{"sudo" "env" "time" "nohup" "command" "exec"})

(defn- basename [^String s]
  (let [i (str/last-index-of s "/")]
    (if i (subs s (inc i)) s)))

(defn- name-char? [c] (or (Character/isLetterOrDigit (char c)) (= \_ c)))

(defn- assignment?
  "`NAME=value`, a shell variable assignment."
  [^String s]
  (let [i (str/index-of s "=")]
    (boolean (and i (pos? i)
                  (not (Character/isDigit (.charAt s 0)))
                  (every? name-char? (subs s 0 i))))))

(defn- strip-prefix
  "`toks` without leading assignments and wrapper commands."
  [toks]
  (drop-while #(or (assignment? %) (wrappers %)) toks))

(defn- shell-operand
  "The script file operand of a shell invocation's arguments, or nil when it
   runs `-c` or reads stdin."
  [args]
  (loop [[a & more] args]
    (cond
      (nil? a)                    nil
      (= "-c" a)                  nil
      (#{"-o" "+o" "-O" "+O"} a)  (recur (next more))
      (= "--" a)                  (first more)
      (str/starts-with? a "-")    (recur more)
      (str/starts-with? a "+")    (recur more)
      :else                       a)))

(defn- dynamic? [p] (boolean (some #{\$ \` \* \?} p)))

(defn script-invocation
  "{:path p :via-shell? bool} when the segment `toks` executes a script file,
   else nil."
  [toks]
  (let [[head & args] (strip-prefix toks)]
    (when (and (string? head) (not (str/blank? head)))
      (let [shell? (boolean (shells (basename head)))
            p      (cond
                     shell?                   (shell-operand args)
                     (str/includes? head "/") head)]
        (when (and (string? p) (not (str/blank? p)) (not (dynamic? p)))
          {:path p :via-shell? shell?})))))

(m/=> script-invocation [:=> [:cat [:sequential :any]]
                         [:maybe [:map [:path :string] [:via-shell? :boolean]]]])

(defn- event-cwd
  [event]
  (let [in (:tool/input event)
        v  (fn [k] (when (map? in) (or (get in k) (get in (name k)))))]
    (some #(when (and (string? %) (not (str/blank? %))) %)
          [(v :working_directory) (v :_caller_cwd) (:cwd event)])))

(defn- resolve-path [cwd p]
  (cond
    (str/starts-with? p "/")  p
    (str/starts-with? p "~/") (str (System/getProperty "user.home") (subs p 1))
    cwd                       (.getPath (io/file cwd p))
    :else                     nil))

(defn executed-scripts
  "The scripts the event's command executes, in order:
   [{:path absolute-path :via-shell? bool}]."
  [event]
  (try
    (let [cmd (gm/command-of event)]
      (if-not (string? cmd)
        []
        (loop [[toks & more] (gm/command-segments cmd)
               cwd (event-cwd event)
               out []]
          (if (nil? toks)
            out
            (let [toks (vec toks)]
              (if (= "cd" (first toks))
                (let [d (second toks)]
                  (recur more (when (and (string? d) (not (dynamic? d))) (resolve-path cwd d)) out))
                (let [inv (script-invocation toks)
                      abs (some->> (:path inv) (resolve-path cwd))]
                  (recur more cwd (cond-> out abs (conj (assoc inv :path abs)))))))))))
    (catch Throwable _unparseable-command-runs-no-script [])))

(m/=> executed-scripts [:=> [:cat :any] [:vector [:map [:path :string] [:via-shell? :boolean]]]])

(defn read-script-if-present
  "The text of the script at `path`, or nil when it is not a small readable
   text file (see the namespace docstring)."
  [path]
  (try
    (let [f (io/file path)]
      (when (and (.isFile f) (.canRead f) (<= (.length f) max-script-bytes))
        (let [text (slurp f)]
          (when-not (str/includes? text "\u0000")
            text))))
    (catch Throwable _unreadable-file-is-no-script nil)))

(def default-ports
  "Ports over the real filesystem."
  {:read-script read-script-if-present})

(defn script-texts
  "The texts of the scripts the event's command executes, read through `ports`."
  [{:keys [read-script]} event]
  (into [] (keep (fn [{:keys [path]}]
                   (try (read-script path) (catch Throwable _failing-port-is-no-script nil))))
        (executed-scripts event)))

(defn make-argv-scripts-pred
  "`:pred/argv-match-scripts` over `ports`: true when the command, or the text
   of a script it executes, invokes `:match/argv`. No `:match/argv` matches
   nothing."
  [ports]
  (fn [event match-spec]
    (boolean
     (when-let [argv (some-> (:match/argv match-spec) seq vec)]
       (let [cmd (gm/command-of event)]
         (or (gm/argv-match? cmd argv)
             (some #(gm/argv-match? % argv) (script-texts ports event))))))))
