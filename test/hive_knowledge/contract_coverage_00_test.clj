(ns hive-knowledge.contract-coverage-00-test
  "Contract-coverage gate for batch hive-knowledge-00: the 13 root-level
   namespaces of src/hive_knowledge/. Every public fn carries an `m/=>`
   contract or a reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(def ^:private recursive-delegate
  "Recurses through any data (map, vector, scalar) and answers the same kind:
   input passed through with no :dr/* extension, a compressed copy with one.
   Its true contract is :any -> :any, which would only suppress generation.")

(def ^:private broker-port
  "Returns whatever its :start-fn port built (an IResourceBroker in
   production, any stub in tests); a contract would be :any in and out.")

(cov/deftest-contract-coverage hive-knowledge-00-is-contracted
  {:paths  ["src/hive_knowledge/broker.clj"
            "src/hive_knowledge/contracts.clj"
            "src/hive_knowledge/contracts_provider.clj"
            "src/hive_knowledge/conversation_patch.clj"
            "src/hive_knowledge/core.clj"
            "src/hive_knowledge/done_archive.clj"
            "src/hive_knowledge/done_archive_addon.clj"
            "src/hive_knowledge/dsl_response_compact.clj"
            "src/hive_knowledge/forge_belt_defaults.clj"
            "src/hive_knowledge/init.clj"
            "src/hive_knowledge/pre_tool_use.clj"
            "src/hive_knowledge/protocols.clj"
            "src/hive_knowledge/role_addon.clj"]
   :exempt {'hive-knowledge.broker/broker                         broker-port
            'hive-knowledge.broker/heap-observe!                  broker-port
            'hive-knowledge.broker/make-broker                    broker-port
            'hive-knowledge.dsl-response-compact/compact-response recursive-delegate
            'hive-knowledge.dsl-response-compact/compress         recursive-delegate
            'hive-knowledge.dsl-response-compact/minimal-response recursive-delegate}})
