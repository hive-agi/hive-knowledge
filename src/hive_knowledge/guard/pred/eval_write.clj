;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.eval-write
  "`:pred/eval-writes-path`: REPL code whose write call TARGETS a path that
   matches `:match/writes-path`.

   `:pred/eval-calls` plus a path regex over the whole code judged a write verb
   anywhere and a source path anywhere, so an eval that `load-file`d a `.clj`
   and `spit` a result to a `.edn` was refused. This judges the write's own first argument: a
   string literal, a form holding a string literal (`(io/file dir \"a.clj\")`),
   or a symbol bound to a string literal in the same code. A target it cannot
   resolve to a literal matches nothing. Textual, like its sibling: a path built
   from pieces passes. Total; never throws."
  (:require [clojure.string :as str]
            [hive-guard.core.match :as gm]
            [malli.core :as m]))

(def default-calls
  "Write verbs judged when the spec names none."
  ["spit" "clojure.java.io/writer" "io/writer"])

(defn- skip-ws [^String s i]
  (loop [i i]
    (if (and (< i (count s)) (Character/isWhitespace (.charAt s (int i)))) (recur (inc i)) i)))

(defn- string-end
  "Index just past the string literal opening at `i`."
  [^String s i]
  (loop [j (inc i)]
    (cond (>= j (count s)) (count s)
          (= \\ (.charAt s (int j))) (recur (+ j 2))
          (= \" (.charAt s (int j))) (inc j)
          :else (recur (inc j)))))

(defn- form-end
  "Index just past the one form starting at `i`, or `i` when none starts."
  [^String s i]
  (let [n (count s)]
    (if (>= i n)
      i
      (let [c (.charAt s (int i))]
        (cond
          (= \" c) (string-end s i)
          (contains? #{\( \[ \{} c)
          (loop [j (inc i) depth 1]
            (cond (>= j n) n
                  :else (let [d (.charAt s (int j))]
                          (cond (= \" d)                        (recur (string-end s j) depth)
                                (contains? #{\( \[ \{} d)       (recur (inc j) (inc depth))
                                (contains? #{\) \] \}} d)       (if (= 1 depth) (inc j) (recur (inc j) (dec depth)))
                                :else                           (recur (inc j) depth)))))
          :else (loop [j i]
                  (if (or (>= j n)
                          (Character/isWhitespace (.charAt s (int j)))
                          (contains? #{\( \) \[ \] \{ \}} (.charAt s (int j))))
                    j
                    (recur (inc j)))))))))

(defn- string-literals [form]
  (map second (re-seq #"\"((?:[^\"\\]|\\.)*)\"" form)))

(defn- symbol-literals
  "String literals the code binds to `sym`: `(def sym \"..\")` or a `[sym \"..\"]` pair."
  [code sym]
  (let [q (java.util.regex.Pattern/quote sym)]
    (map second (re-seq (re-pattern (str "(?:^|[\\s(\\[])" q "\\s+\"((?:[^\"\\\\]|\\\\.)*)\"")) code))))

(defn write-targets
  "The literal path strings the first argument of each call of `calls` in
   `code` names or is bound to. Pure."
  [code calls]
  (when (string? code)
    (vec
     (for [call calls
           :let [re (re-pattern (str "(?:\\(\\s*|#')" (java.util.regex.Pattern/quote call) "(?=[\\s)\\]])"))]
           :let [ms (re-matcher re code)]
           _ (take-while some? (repeatedly #(when (.find ms) (.end ms))))
           :let [start (skip-ws code (.end ms))
                 end   (form-end code start)
                 arg   (subs code start end)]
           lit (cond
                 (str/blank? arg)                  []
                 (re-matches #"[^\s()\[\]{}\"]+" arg) (symbol-literals code arg)
                 :else                             (string-literals arg))]
       lit))))

(m/=> write-targets [:=> [:cat :any [:sequential :string]] [:maybe [:vector :string]]])

(defn eval-writes-path?
  "True when a write call in `code` targets a literal path matching `path-re`."
  [code calls path-re]
  (boolean (some #(re-find path-re %) (write-targets code calls))))

(m/=> eval-writes-path? [:=> [:cat :any [:sequential :string] :any] :boolean])

(defn pred-eval-writes-path
  "`:pred/eval-writes-path`: `:match/writes-path` (regex source) over the write
   targets of `:match/calls` (default `default-calls`)."
  [event match-spec]
  (boolean
   (try
     (when-let [src (:match/writes-path match-spec)]
       (eval-writes-path? (gm/command-of event)
                          (or (seq (:match/calls match-spec)) default-calls)
                          (re-pattern src)))
     (catch Exception _could-not-judge false))))

(m/=> pred-eval-writes-path [:=> [:cat :map :any] :boolean])

(defn register-preds!
  "Install `:pred/eval-writes-path`. Idempotent."
  []
  (gm/register-pred! :pred/eval-writes-path #'pred-eval-writes-path))

(m/=> register-preds! [:=> [:cat] :any])
