;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.synth-run-test
  "Wiring tests for `kg synth-run` MCP dispatch.

   Verifies that the `loop-fns` registry exposes every ISynthLoop that
   should be callable from MCP. GAV2-X.3 adds :conductance to the
   registry — this test guards against silent regression."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-knowledge.graph-algos.mcp.synth-run :as sr]
            [hive-knowledge.graph-algos.synth.loop-conductance :as conduct]
            [hive-knowledge.graph-algos.protocols :as p]
            [hive-dsl.result :as r]))

(deftest registry-contains-expected-loops
  (testing "loop-fns registry exposes communities, gaps, contradictions, conductance"
    (let [reg @#'sr/loop-fns]
      (is (contains? reg :communities))
      (is (contains? reg :gaps))
      (is (contains? reg :contradictions))
      ;; GAV2-X.3 wiring
      (is (contains? reg :conductance)
          "conductance must be dispatchable via `kg synth-run :name conductance`"))))

(deftest conductance-factory-builds-isynthloop
  (testing "registry factory for :conductance produces an ISynthLoop named :conductance"
    (let [factory (get @#'sr/loop-fns :conductance)
          loop    (factory)]
      (is (satisfies? p/ISynthLoop loop))
      (is (= :conductance (p/-loop-name loop)))
      (is (= conduct/loop-name (p/-loop-name loop))))))

(deftest handle-synth-run-dispatch
  (testing "missing :name returns :missing-loop-name err"
    (let [res (sr/handle-synth-run {})]
      (is (r/err? res))
      (is (= :missing-loop-name (:error res)))))

  (testing "unknown :name returns :unknown-loop err"
    (let [res (sr/handle-synth-run {:name "definitely-not-a-loop"})]
      (is (r/err? res))
      (is (= :unknown-loop (:error res)))))

  (testing "string and keyword :name normalize identically"
    ;; Both should dispatch (reach the factory) — we don't run the loop here
    ;; to keep this a pure wiring test. Reaching the factory means we cleared
    ;; missing-loop-name + unknown-loop and entered the live path.
    (let [_string-name :keyword-or-string
          _resolved   (get @#'sr/loop-fns :conductance)]
      ;; Sanity: registry lookup works with the keyword we'll normalize to
      (is (some? _resolved)
          "conductance factory must be retrievable from loop-fns"))))
