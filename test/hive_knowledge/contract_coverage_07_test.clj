(ns hive-knowledge.contract-coverage-07-test
  "Contract-coverage gate for batch covf/hive-knowledge-07:
   graph/navigate + every dir under graph_algos except synth (batch 08).
   Every public defn carries an `m/=>` contract or a reasoned exemption
   below. graph_algos/protocols.clj declares protocols only (no defns);
   their laws live in the port-contract suites, not per-method contracts."
  {:clj-kondo/config '{:lint-as {hive-schemas.coverage/deftest-contract-coverage clojure.core/def}}}
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-07-is-contracted
  {:paths ["src/hive_knowledge/graph/navigate"
           "src/hive_knowledge/graph_algos/adapters"
           "src/hive_knowledge/graph_algos/algo"
           "src/hive_knowledge/graph_algos/hydrate"
           "src/hive_knowledge/graph_algos/mcp"
           "src/hive_knowledge/graph_algos/ranking"
           "src/hive_knowledge/graph_algos/backends.clj"
           "src/hive_knowledge/graph_algos/protocols.clj"
           "src/hive_knowledge/graph_algos/schema.clj"]
   :exempt {}})
