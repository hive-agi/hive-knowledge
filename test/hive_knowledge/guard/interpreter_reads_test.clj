;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.interpreter-reads-test
  "The interpreter-read patterns moved to hive-guard.core.interpreter-reads
   with the rest of the engine. hive-knowledge always has hive-system on the
   classpath, so here the namespace MUST scan through hive-system.pattern;
   this pins that the host takes the construct path, not the regex fallback."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-guard.core.interpreter-reads :as interpreter-reads]
            [hive-system.pattern.core :as pattern]))

(deftest the-host-scans-through-the-pattern-subsystem
  (is (interpreter-reads/via-pattern-subsystem?)))

(deftest every-pattern-is-registered-with-the-pattern-subsystem
  (doseq [id [:guard.interpreter-read/slurp :guard.interpreter-read/open
              :guard.interpreter-read/read-text :guard.interpreter-read/io-reader]]
    (is (contains? (pattern/match? id "") :ok) (str id " resolves"))))

(deftest each-interpreter-read-yields-its-path
  (testing "clojure slurp, with any whitespace"
    (is (= ["src/a.clj"] (interpreter-reads/paths "(slurp \"src/a.clj\")")))
    (is (= ["m"] (interpreter-reads/paths "(slurp\n\"m\")"))))
  (testing "python open without a mode, and with a read mode"
    (is (= ["f.py"] (interpreter-reads/paths "open('f.py')")))
    (is (= ["g"] (interpreter-reads/paths "open(\"g\", 'rb')")))
    (is (= ["k"] (interpreter-reads/paths "open( 'k' , \"rt+\" )"))))
  (testing "pathlib read_text / read_bytes"
    (is (= ["p.txt"] (interpreter-reads/paths "Path('p.txt').read_text()")))
    (is (= ["q"] (interpreter-reads/paths "Path(\"q\") .read_bytes("))))
  (testing "clojure.java.io reader"
    (is (= ["r.edn"] (interpreter-reads/paths "(io/reader \"r.edn\")"))))
  (testing "inside a heredoc body"
    (is (= ["/etc/x"]
           (interpreter-reads/paths "python3 - <<EOF\nprint(open('/etc/x').read())\nEOF")))))

(deftest a-write-mode-or-no-interpreter-is-not-a-read
  (is (empty? (interpreter-reads/paths "open('h', 'w')")))
  (is (empty? (interpreter-reads/paths "cat a > b")))
  (is (empty? (interpreter-reads/paths nil))))
