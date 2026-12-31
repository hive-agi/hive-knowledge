;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.contract-coverage-11-test
  "Contract-coverage gate for batch hive-knowledge-11:
   kanban/context_for_task (+events, +use_cases), lifecycle, lsp_inference
   (+tools). Every public defn in the paths below carries an `m/=>` contract."
  (:require [hive-schemas.coverage :as cov]))

(cov/deftest-contract-coverage hive-knowledge-11-is-contracted
  {:paths  ["src/hive_knowledge/kanban/context_for_task"
            "src/hive_knowledge/lifecycle"
            "src/hive_knowledge/lsp_inference"]
   :exempt {}})
