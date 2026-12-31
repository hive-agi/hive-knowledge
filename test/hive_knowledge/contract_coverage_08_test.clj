(ns hive-knowledge.contract-coverage-08-test
  "Contract-coverage gate for batch hive-knowledge-08: graph_algos/synth/*.
   Every public fn carries an `m/=>` contract or a reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-08-is-contracted
  {:paths  ["src/hive_knowledge/graph_algos/synth"]
   :exempt {'hive-knowledge.graph-algos.synth.loop-communities/lookup
            "Answers whatever community label Louvain assigned (an opaque value, int in practice but not promised) or nil, so its only truthful output schema is :any, an :any-saturated contract. members and list-communities, which read the same store, are contracted."}})
