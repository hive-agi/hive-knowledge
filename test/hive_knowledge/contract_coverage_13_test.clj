(ns hive-knowledge.contract-coverage-13-test
  "Contract-coverage gate for batch hive-knowledge-13: vector/*.
   Every public fn carries an `m/=>` contract or a reasoned exemption below.
   protocol.clj and store.clj declare protocols only (no defns); their laws
   live in deftest-port-contract suites, not per-method contracts."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-13-is-contracted
  {:paths  ["src/hive_knowledge/vector"]
   :exempt {}})
