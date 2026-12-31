(ns hive-knowledge.contract-coverage-14-test
  "Contract-coverage gate for batch hive-knowledge-14: distill/* (plan
   KG-LIFECYCLE, the synthetic -> emerged memory loop). Every public fn
   carries an `m/=>` contract or a reasoned exemption below."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-14-is-contracted
  {:paths  ["src/hive_knowledge/distill"]
   :exempt {}})
