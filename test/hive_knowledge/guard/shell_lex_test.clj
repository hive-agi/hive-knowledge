;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.shell-lex-test
  "The heredoc-aware lexer the guard reads commands through. Total and pure
   over any string; the facets pin the shape `lex` promises its readers
   (`attribution-scope`, the readiness seam)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [clojure.test.check.generators :as gen]
            [hive-knowledge.guard.shell-lex :as lex]
            [hive-test.trifecta :refer [deftrifecta]]
            [malli.core :as m]))

(def ^:private gen-shell
  ;; Snippets that reach the real branches: separators, quotes, redirects,
  ;; heredocs, here-strings, command substitution.
  (let [frag (gen/elements ["echo hi" "git push" "a|b" "x && y" "ls > /tmp/o"
                            "cat <<EOF\nbody\nEOF" "cmd <<< \"here\""
                            "echo $(date)" "echo 'q u o'"])]
    (gen/fmap #(str/join " ; " %) (gen/vector frag 0 3))))

(deftrifecta lex-contract
  hive-knowledge.guard.shell-lex/lex
  {:golden-path "test/golden/guard/shell-lex.edn"
   :apply?      true
   :cases       {:empty        [""]
                 :simple       ["echo hi"]
                 :pipe         ["echo hi | grep h > /tmp/x"]
                 :heredoc      ["cat <<EOF\nhello\nEOF"]
                 :and-or       ["a && b || c"]}
   :gen         (gen/fmap vector gen-shell)
   :pred        (fn [cmds]
                  (and (vector? cmds)
                       (every? #(m/validate hive-knowledge.guard.shell-lex/SimpleCommand %) cmds)))
   :num-tests   200
   :mutations   [["drops-heredocs" (fn [s] (mapv #(assoc % :heredocs []) (lex/lex s)))]
                 ["drops-outs"     (fn [s] (mapv #(assoc % :outs []) (lex/lex s)))]
                 ["drops-seps"     (fn [s] (mapv #(assoc % :sep nil) (lex/lex s)))]]})

(deftest lex-is-total-over-arbitrary-input
  (doseq [s (gen/sample gen/string 100)]
    (is (vector? (lex/lex s)))))

(deftest nil-lexes-as-empty
  (is (= [] (lex/lex nil))))
