(ns hive-knowledge.contract-coverage-04-test
  "Contract-coverage gate for batch hive-knowledge-04 (crystal, done_archive,
   dsl, enrichment). Grows file by file as the batch is contracted; a path
   listed here must stay fully contracted or exempted with a reason."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-04-is-contracted
  {:paths  ["src/hive_knowledge/enrichment/data.clj"
            "src/hive_knowledge/enrichment/pipeline.clj"
            "src/hive_knowledge/enrichment/collectors"
            "src/hive_knowledge/enrichment/promoters"
            "src/hive_knowledge/crystal/util.clj"
            "src/hive_knowledge/done_archive"
            "src/hive_knowledge/dsl"
            "src/hive_knowledge/enrichment/envelope.clj"
            "src/hive_knowledge/enrichment/tools.clj"
            "src/hive_knowledge/crystal/synthesis.clj"]
   :exempt {}})
