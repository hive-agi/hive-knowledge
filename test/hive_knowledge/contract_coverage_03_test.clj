(ns hive-knowledge.contract-coverage-03-test
  "Contract-coverage gate for batch hive-knowledge-03: catchup/* and
   conversation_patch/*. Every public fn carries an `m/=>` contract or a
   reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-03-is-contracted
  {:paths  ["src/hive_knowledge/catchup/enrichment.clj"
            "src/hive_knowledge/catchup/enrichment_cache.clj"
            "src/hive_knowledge/catchup/grounding.clj"
            "src/hive_knowledge/catchup/insights.clj"
            "src/hive_knowledge/catchup/kg_traversal.clj"
            "src/hive_knowledge/catchup/lens.clj"
            "src/hive_knowledge/catchup/lens_addon.clj"
            "src/hive_knowledge/catchup/piggyback.clj"
            "src/hive_knowledge/catchup/piggyback_rank.clj"
            "src/hive_knowledge/catchup/reconciliation.clj"
            "src/hive_knowledge/catchup/resolve.clj"
            "src/hive_knowledge/conversation_patch/algebra.clj"
            "src/hive_knowledge/conversation_patch/replay.clj"
            "src/hive_knowledge/conversation_patch/state.clj"]
   :exempt {'hive-knowledge.catchup.enrichment-cache/through
            "Polymorphic memoizer: returns whatever compute-fn returns (any cached value), so its only truthful output schema is :any, an :any-saturated contract. cache-key and fingerprint, which decide what it caches, are contracted."}})
