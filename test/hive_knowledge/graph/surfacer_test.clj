;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.surfacer-test
  "Trifecta facet for graph.surfacer/triggered? (the pure graph-mass gate).
   surface-scope / surface! run the Louvain + naming pipeline over the host
   KG; they are contracted in src and exercised through their callers."
  (:require [hive-schemas.coverage :as cov]
            [hive-schemas.test :as hst]
            [hive-knowledge.graph.surfacer :as surfacer]))

(hst/deftrifecta-from-schema triggered-law
  hive-knowledge.graph.surfacer/triggered?
  {:in        [:map
               [:new-l2 {:optional true} [:int {:min 0 :max 120}]]
               [:new-axioms {:optional true} [:int {:min 0 :max 12}]]
               [:unnamed-clusters {:optional true} [:int {:min 0 :max 8}]]]
   :out       :boolean
   :rel       (fn [metrics out]
                (let [{:keys [new-l2 new-axioms unnamed-clusters]
                       :or {new-l2 0 new-axioms 0 unnamed-clusters 0}} metrics
                      t surfacer/trigger-thresholds]
                  (= out (boolean (or (>= new-l2 (:new-l2 t))
                                      (>= new-axioms (:new-axioms t))
                                      (>= unnamed-clusters (:unnamed-clusters t)))))))
   :num-tests 100})

(cov/deftest-contract-coverage surfacer-is-contracted
  {:paths  ["src/hive_knowledge/graph/surfacer.clj"]
   :exempt {}})
