;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.guard.pred.plan-trifecta-test
  "Trifecta for the pure `plan-contents`: property over the contract schema,
   mutants from the output schema."
  (:require [hive-schemas.test :as hst]
            [hive-knowledge.guard.pred.plan]))

(def PlanContentsOut [:sequential :string])

(hst/deftrifecta-from-schema plan-contents-trifecta
  hive-knowledge.guard.pred.plan/plan-contents
  {:in  [:cat :any]
   :out PlanContentsOut
   :rel (fn [_in out] (every? string? out))
   :num-tests 100})
