(ns hive-knowledge.contract-coverage-02-test
  "Contract-coverage gate for batch hive-knowledge-02: audit/*, backends/health,
   basic_tools/*, broker/config. Every public fn carries an `m/=>` contract or
   a reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-02-is-contracted
  {:paths  ["src/hive_knowledge/audit/detectors.clj"
            "src/hive_knowledge/audit/kondo_heal.clj"
            "src/hive_knowledge/audit/kondo_heal_apply.clj"
            "src/hive_knowledge/audit/kondo_heal_oracle.clj"
            "src/hive_knowledge/audit/kondo_sync.clj"
            "src/hive_knowledge/audit/malli_generative_check.clj"
            "src/hive_knowledge/audit/malli_instrument.clj"
            "src/hive_knowledge/audit/malli_kondo_types.clj"
            "src/hive_knowledge/audit/pipeline.clj"
            "src/hive_knowledge/audit/tools.clj"
            "src/hive_knowledge/backends/health.clj"
            "src/hive_knowledge/basic_tools/compression.clj"
            "src/hive_knowledge/basic_tools/format.clj"
            "src/hive_knowledge/basic_tools/overload.clj"
            "src/hive_knowledge/basic_tools/response.clj"
            "src/hive_knowledge/basic_tools/smart.clj"
            "src/hive_knowledge/basic_tools/tools.clj"
            "src/hive_knowledge/broker/config.clj"]
   :exempt {}})
