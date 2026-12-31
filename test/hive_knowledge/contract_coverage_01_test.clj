(ns hive-knowledge.contract-coverage-01-test
  "Contract-coverage gate for batch hive-knowledge-01 (cov-fleet): every
   public defn in these files carries an `m/=>` contract or a reasoned
   exemption. CI keeps the number."
  {:clj-kondo/config '{:lint-as {hive-schemas.coverage/deftest-contract-coverage clojure.core/def}}}
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage batch-01-is-contracted
  {:paths  ["src/hive_knowledge/activation/addon.clj"
            "src/hive_knowledge/activation/block.clj"
            "src/hive_knowledge/activation/condition.clj"
            "src/hive_knowledge/activation/defaults.clj"
            "src/hive_knowledge/activation/engine.clj"
            "src/hive_knowledge/activation/fleet.clj"
            "src/hive_knowledge/activation/frontier.clj"
            "src/hive_knowledge/activation/registry.clj"
            "src/hive_knowledge/activation/resolver.clj"
            "src/hive_knowledge/activation/rule.clj"
            "src/hive_knowledge/activation/spread.clj"
            "src/hive_knowledge/activation/telemetry.clj"
            "src/hive_knowledge/agent/budget.clj"
            "src/hive_knowledge/agent/catchup_digest.clj"
            "src/hive_knowledge/agent/context.clj"
            "src/hive_knowledge/agent/loop_context.clj"
            "src/hive_knowledge/agent/memory_interceptors.clj"
            "src/hive_knowledge/agent/multi_batch.clj"
            "src/hive_knowledge/agent/reconstruction.clj"
            "src/hive_knowledge/agent/wrap_lifecycle.clj"
            "src/hive_knowledge/assay/arm_logic.clj"
            "src/hive_knowledge/assay/proposer.clj"]
   :exempt {'hive-knowledge.agent.multi-batch/extract-result-data
            "Any MCP result in; its parsed JSON, or the result itself
             unchanged, out. The true contract is :any -> :any, which would
             count as coverage while asserting nothing."}})
