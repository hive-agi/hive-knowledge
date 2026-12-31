;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.provenance.core-shell-test
  "shell-exec must never block on a child's inherited stdout.

   Reading a child's stdout to EOF blocks until the LAST holder of the write
   end closes it, so a command that leaves a background process behind hung
   the unbounded slurp for as long as that process lived."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.provenance.core]))

(def ^:private run-bounded @#'hive-knowledge.provenance.core/run-bounded)
(def ^:private shell-exec @#'hive-knowledge.provenance.core/shell-exec)

(defn- elapsed-ms [f]
  (let [t0 (System/nanoTime)
        v  (f)]
    [v (quot (- (System/nanoTime) t0) 1000000)]))

(deftest returns-trimmed-stdout-on-success
  (is (= "hi" (shell-exec "." "sh" "-c" "echo '  hi  '"))))

(deftest nil-on-non-zero-exit
  (is (nil? (shell-exec "." "sh" "-c" "echo out; exit 3"))))

(deftest nil-on-missing-binary
  (is (nil? (shell-exec "." "definitely-not-a-binary-t1112"))))

(deftest background-holder-of-stdout-does-not-hang
  (testing "the child exits at once but a backgrounded grandchild keeps stdout open for 8 s"
    (let [[_ ms] (elapsed-ms #(shell-exec "." "sh" "-c" "sleep 8 & echo hi"))]
      (is (< ms 4000) (str "shell-exec blocked " ms " ms on an inherited stdout")))))

(deftest timeout-kills-a-hung-child
  (let [[v ms] (elapsed-ms #(run-bounded "." 300 ["sleep" "10"]))]
    (is (nil? v))
    (is (< ms 3000) (str "run-bounded waited " ms " ms past a 300 ms budget"))))
