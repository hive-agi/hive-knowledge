(ns hive-knowledge.contract-coverage-05-test
  "Contract-coverage gate for batch hive-knowledge-05: forge/* and friction/*.
   Every public fn carries an `m/=>` contract or a reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-05-is-contracted
  {:paths  ["src/hive_knowledge/forge/belt.clj"
            "src/hive_knowledge/friction/addon.clj"
            "src/hive_knowledge/friction/core.clj"
            "src/hive_knowledge/friction/hypothesis.clj"
            "src/hive_knowledge/friction/hypothesizer.clj"
            "src/hive_knowledge/friction/schema.clj"
            "src/hive_knowledge/friction/store.clj"]
   :exempt {'hive-knowledge.forge.belt/handle-error
            "Never returns: it always throws ex-info carrying the failing phase. A contract has no output to state (any output schema is vacuous), and the throw is pinned by belt-test's facet instead."}})
