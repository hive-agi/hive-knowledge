;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.identity-scope
  "WHAT the commit-identity guard reads: the command a shell runs, not the
   prose it carries.

   `:guard/commit-identity-is-pedro` is a regex over the serialized tool input.
   A `git commit -F - <<'EOF'` whose body quotes `git config user.name X` or
   `--author=X` is therefore refused as if it set an identity, though the body is only a message.

   `:pred/git-identity-pattern` applies the rule's own `:match/identity-pattern`
   through the engine's input-pattern stage, with one change: the texts that
   are only ever DATA are removed first.

     - the heredoc bodies of a command that does not execute them: git, gh,
       tea, cat, tee. A body fed to a shell, eval, xargs or ssh stays, because
       there it is a command;
     - the `-m`/`--message` value of git commit and tag, unless it holds a
       command substitution, which does run.

   If any command in the text runs a shell, nothing is removed. When a value
   cannot be located in the text exactly, it is left in: the predicate errs
   toward judging more, never less. Pure and total."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.shell-lex :as lex]))

(def data-heads
  "Programs that read a heredoc as data."
  #{"git" "gh" "tea" "cat" "tee"})

(def executing-heads
  "Programs that run text they are given. One of these anywhere in the command
   switches stripping off."
  #{"bash" "sh" "zsh" "dash" "ksh" "fish" "eval" "source" "." "xargs" "ssh" "sudo"
    "env" "exec" "nohup" "timeout" "python" "python3" "node" "ruby" "perl" "bb"})

(def ^:private message-flags
  {:short #{"-m"} :long #{"--message"}})

(defn- substitution?
  [s]
  (boolean (or (str/includes? s "$(") (str/includes? s "`"))))

(defn- message-values
  "The `-m`/`--message` values of a lexed git commit or tag."
  [words]
  (when (and (= "git" (some-> (first words) lex/basename))
             (some #{"commit" "tag"} words))
    (loop [[a & more] (rest words) out []]
      (cond
        (nil? a)                      out
        (= "--" a)                    out
        (contains? (:short message-flags) a)
        (recur (rest more) (cond-> out (first more) (conj (first more))))
        (str/starts-with? a "--message=")
        (recur more (conj out (subs a (count "--message="))))
        (and (str/starts-with? a "-m") (not (str/starts-with? a "--")) (< 2 (count a)))
        (recur more (conj out (subs a 2)))
        :else (recur more out)))))

(defn data-free-command
  "`command` with the heredoc bodies and commit messages that are only data
   removed, or `command` itself when it runs a shell or nothing can be said."
  [command]
  (let [command (str command)
        cmds    (lex/lex command)
        heads   (keep lex/head-of cmds)]
    (if (some executing-heads heads)
      command
      (reduce
       (fn [text {:keys [words heredocs] :as cmd}]
         (let [head   (lex/head-of cmd)
               bodies (when (contains? data-heads head) (remove str/blank? heredocs))
               msgs   (remove substitution? (message-values words))
               drop1  (fn [t v] (if (and (seq v) (str/includes? t v)) (str/replace-first t v "") t))]
           (as-> text t
             (reduce drop1 t bodies)
             (reduce drop1 t msgs))))
       command
       cmds))))

(defn make-pred
  "`:pred/git-identity-pattern`: true when the rule's `:match/identity-pattern`
   matches the event's tool input once the data texts are removed from its
   command. No pattern matches nothing. A command that cannot be lexed is judged
   whole."
  []
  (fn [event match-spec]
    (boolean
     (when-let [p (:match/identity-pattern match-spec)]
       (let [input   (:tool/input event)
             command (or (:command input) (get input "command"))
             cleaned (if (string? command)
                       (try (data-free-command command)
                            (catch Throwable _unlexable command))
                       command)
             event'  (if (string? command)
                       (assoc-in event [:tool/input :command] cleaned)
                       event)]
         ((var-get #'gm/input-pattern-matches?) {:match/input-pattern p} event'))))))
