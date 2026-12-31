;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.decide-metrics-test
  "`decide` is timed as `[:guard/decide label]` with a bounded label."
  (:require [clojure.test :refer [deftest is testing]]
            [hive-knowledge.guard.addon :as addon]))

(deftest decide-label-is-bounded
  (testing "tool name for a tool phase, phase name otherwise, \"-\" for junk"
    (is (= "bash" (addon/decide-label {:guard/phase :pre-tool :tool/name "bash"})))
    (is (= 64 (count (addon/decide-label {:tool/name (apply str (repeat 200 "x"))}))))
    (is (= "stop" (addon/decide-label {:guard/phase :stop})))
    (is (= "-" (addon/decide-label nil)))
    (is (= "-" (addon/decide-label {:tool/name ""})))))

(deftest record-decide-is-total
  (is (nil? (addon/record-decide! "bash" (System/nanoTime) :ok))))

(deftest decide-stays-total-with-an-unknown-harness
  (testing "a gap still answers a map; recording never breaks the seam"
    (is (map? (addon/decide ::no-such-harness {:tool "bash"})))))
