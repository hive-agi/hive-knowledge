;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.broad-kill-test
  "Teeth for `:pred/broad-process-kill` (friction 20261121182435-22d1d90a): a
   kill by a pattern that reads the JVM / REPL stack is refused, a kill of one
   pid, one port or one unique pattern passes."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.match :as gm]
            [hive-knowledge.guard.pred.broad-kill :as bk]))

(defn- ev [cmd] {:guard/phase :pre-tool :tool/name "Bash" :tool/input {:command cmd}})

(defn- fires? [cmd] (true? (bk/pred-broad-process-kill (ev cmd) {})))

(deftest broad-patterns-fire
  (doseq [cmd ["pkill -f nrepl.cmdline.*cider"
               "pkill -f 'nrepl.cmdline --port 0'"
               "pkill -f java"
               "pkill java"
               "pkill -x java"
               "pkill -9 -f hive-mcp"
               "pkill -f clojure"
               "pkill -fi NREPL"
               "pkill -f 'clojure.main -m nrepl'"
               "pkill -u alice"
               "killall java"
               "killall -u alice"
               "killall -r 'java.*'"
               "sudo pkill -f nrepl"
               "timeout 5 pkill -f cider"
               "cd x && pkill -f cider"
               "bash -c 'pkill -f nrepl'"
               "bash <<'EOF'\npkill -f nrepl\nEOF"
               "kill $(pgrep -f nrepl)"
               "kill -9 `pidof java`"
               "kill $(ps aux | grep nrepl | awk '{print $2}')"
               "pgrep -f java | xargs kill"
               "ps aux | grep java | awk '{print $2}' | xargs kill"
               "pkill -f \"$PAT\""]]
    (is (fires? cmd) cmd)))

(deftest specific-kills-and-mentions-pass
  (doseq [cmd ["kill 12345"
               "kill -9 12345"
               "fuser -k 7963/tcp"
               "kill $(lsof -ti :7963)"
               "kill $(cat .nrepl.pid)"
               "pkill -f 7963"
               "pkill -f 'port 7963'"
               "pkill -f 'nrepl.*--port 7963'"
               "pkill -f /home/alice/PP/hive/.worktrees/hive-knowledge/friction-guard-kill-carto"
               "pkill -f 'shadow-cljs watch app'"
               "pkill -F /tmp/x.pid"
               "pkill -P 12345"
               "pkill chrome"
               "killall firefox"
               "pgrep -f java"
               "pgrep -f nrepl | head"
               "ps aux | grep java"
               "echo 'pkill -f java'"
               "git commit -m 'pkill -f java'"
               "cat <<'EOF'\npkill -f java\nEOF"
               ""]]
    (is (not (fires? cmd)) cmd)))

(deftest total-over-odd-input
  (is (false? (bk/pred-broad-process-kill {:tool/name "Bash" :tool/input {}} {})))
  (is (false? (bk/pred-broad-process-kill {} nil)))
  (testing "an unparseable regex is read literally"
    (is (false? (bk/pattern-broad? "(unclosed" {:full? true})))))

(deftest registered-and-judged-through-the-engine
  (bk/register-preds!)
  (let [rule {:rule/id      :test/no-broad-kill
              :rule/phases  #{:pre-tool}
              :rule/match   {:match/tool ["Bash"] :match/pred :pred/broad-process-kill}
              :rule/verdict :deny}]
    (is (gm/known-pred? :pred/broad-process-kill))
    (is (gm/matches? rule (ev "pkill -f nrepl.cmdline")))
    (is (not (gm/matches? rule (ev "fuser -k 7963/tcp"))))))
