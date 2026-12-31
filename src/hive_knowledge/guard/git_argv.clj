;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.git-argv
  "git's argv read just far enough for a guard: the subcommand, its
   arguments, and the directory `-C` moves git to. Pure and total."
  (:require [clojure.string :as str]
            [hive-knowledge.guard.shell-lex :as lex]
            [malli.core :as m]))

(def GitCall
  "One git invocation: its subcommand, the words after it, and the directory
   its `-C` options name, composed in order (nil when none)."
  [:map
   [:git/sub :string]
   [:git/args [:vector :string]]
   [:git/dir [:maybe :string]]])

(def global-value-flags
  "git's global options whose value is the NEXT word. `-C` is read apart.
   `--exec-path` is absent: its value is only ever glued (`--exec-path=x`)."
  #{"-C" "-c" "--git-dir" "--work-tree" "--namespace" "--config-env"})

(defn- join-dir
  "`dir` moved by one `-C d`: an absolute `d` replaces it, a relative one
   joins it."
  [dir d]
  (cond
    (nil? d)                                  dir
    (or (nil? dir) (str/starts-with? d "/")) d
    :else                                     (str dir "/" d)))

(defn parse
  "The GitCall lexed `words` make, or nil when they do not run git or name
   no subcommand."
  [words]
  (when (= "git" (some-> (first words) lex/basename))
    (loop [[a & more] (rest words) dir nil]
      (cond
        (nil? a)                         nil
        (= "-C" a)                       (recur (rest more) (join-dir dir (first more)))
        (contains? global-value-flags a) (recur (rest more) dir)
        (str/starts-with? a "-")         (recur more dir)
        :else                            {:git/sub a :git/args (vec more) :git/dir dir}))))

(m/=> parse [:=> [:cat [:sequential :string]] [:maybe GitCall]])
