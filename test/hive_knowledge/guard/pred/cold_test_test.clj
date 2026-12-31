;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.cold-test-test
  "Teeth for `:pred/cold-test-launch`: one sanctioned heap-capped gate, and
   the ruling holds through wrappers and script files
   (frictions 20261103170204-5e04f7e6, 20261103174427-580cd4cd,
   20261106161118-40d97dac)."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.pred.cold-test :as ct]))

(defn- ev [cmd] {:tool/name "Bash" :cwd "/w" :tool/input {:command cmd}})

(defn- pred-over
  "The predicate over a fake filesystem `scripts` (absolute path -> text).
   Paths are normalized as the real filesystem would (`/w/./t.sh`)."
  [scripts]
  (ct/make-pred {:read-script (fn [p] (get scripts (str (.normalize (java.nio.file.Paths/get (str p) (make-array String 0))))))}))

(deftest the-sanctioned-gate-passes
  (let [p (pred-over {})]
    (doseq [cmd ["hive-clj -J-Xmx2g -M:test -n a.b-test"
                 "hive-clj -J-Xmx1500m -M:test-unit"
                 "cd /r && timeout 900 hive-clj -J-Xmx2048m -M:dev:test -n a.b"
                 "~/.local/bin/blw/hive-clj -J-Xmx2g -M:test"]]
      (is (false? (p (ev cmd) {})) cmd))))

(deftest every-other-launch-is-refused
  (let [p (pred-over {})]
    (doseq [cmd ["clojure -M:test"
                 "clojure -J-Xmx1500m -M:test-unit"
                 "timeout -s KILL 60 clojure -M:test"
                 "rv04-heavy.sh clojure -M:test"
                 "nohup flock -w 10 /tmp/l clj -M:test"
                 "hive-clj -M:test"
                 "hive-clj -J-Xmx4g -M:test"
                 "bash -c 'clojure -M:test'"
                 "cd /x && bin/run-tests --focus a.b"]]
      (is (true? (p (ev cmd) {})) cmd))))

(deftest text-is-not-a-launch
  (let [p (pred-over {})]
    (doseq [cmd ["grep 'clojure -M:test' log"
                 "echo clojure -M:test"
                 "git commit -m 'run clojure -M:test'"
                 "clojure -M:nrepl"
                 "cat <<'EOF'\nclojure -M:test\nEOF"]]
      (is (false? (p (ev cmd) {})) cmd))))

(deftest the-ruling-holds-inside-a-script-file
  (testing "a cold launch in a script the command runs is seen (friction 580cd4cd)"
    (let [p (pred-over {"/w/t.sh"            "#!/bin/sh\nset -e\nclojure -M:test\n"
                        "/w/gate.sh"         "#!/bin/sh\nhive-clj -J-Xmx2g -M:test\n"
                        "/opt/rv04-heavy.sh" "#!/bin/sh\nexec \"$@\"\n"})]
      (is (true? (p (ev "bash t.sh") {})))
      (is (true? (p (ev "./t.sh") {})))
      (is (false? (p (ev "./gate.sh") {})) "a script running the sanctioned gate passes")
      (is (true? (p (ev "/opt/rv04-heavy.sh clojure -M:test") {}))
          "a generic wrapper is judged by what it is handed")
      (is (false? (p (ev "/opt/rv04-heavy.sh hive-clj -J-Xmx2g -M:test") {}))
          "the wrapper handed the gate passes, so the two messages agree"))))

(deftest a-client-handed-the-text-run-tests-is-not-a-launch
  ;; an earlier bug report: an nREPL client line carrying the form
  ;; `(clojure.test/run-tests ...)` starts no JVM.
  (let [p (pred-over {})]
    (doseq [cmd ["bb nrepl-eval.bb 7904 '(clojure.test/run-tests (quote a.b-test))'"
                 "bb -e '(nrepl-eval 7904 \"(clojure.test/run-tests 'a.b-test)\")'"
                 "nrepl-eval 7904 (clojure.test/run-tests)"]]
      (is (false? (p (ev cmd) {})) cmd))
    (doseq [cmd ["bin/run-tests --focus a.b" "cd /x && ./bin/test-sandboxed.sh a"]]
      (is (true? (p (ev cmd) {})) cmd))))

(deftest heap-mb-reads-units
  (is (= 2048 (ct/heap-mb "-J-Xmx2g")))
  (is (= 1500 (ct/heap-mb "-J-Xmx1500m")))
  (is (nil? (ct/heap-mb "-M:test"))))
