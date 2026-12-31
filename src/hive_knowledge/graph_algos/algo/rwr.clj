;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.rwr
  "Random Walk with Restart from a single seed — pure calculation.

   RWR is PPR specialized to a single-source seed distribution. Distinct
   default α (0.2 vs PPR's 0.15) gives a heavier local bias suitable for
   `kg neighbors` (\"more like this\" surface).

   Wraps `algo/ppr` to keep the math centralized."
  (:require [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m]))

(def ^:const default-alpha    0.2)
(def ^:const default-max-iter 100)
(def ^:const default-tol      1e-6)

(defn rwr
  "Compute single-source RWR for `seed-id`.

   edges     - seq of {:from :to :relation :confidence}
   seed-id   - node id
   weight-fn - relation-kw -> weight
   opts      - {:alpha 0.2 :max-iter 50 :tol 1e-6}

   Returns Result<{:scores {id score} :iters int :converged? bool}>."
  ([edges seed-id weight-fn]
   (rwr edges seed-id weight-fn nil))
  ([edges seed-id weight-fn {:keys [alpha max-iter tol]
                             :or {alpha    default-alpha
                                  max-iter default-max-iter
                                  tol      default-tol}}]
   (cond
     (nil? seed-id)
     (r/err :missing-seed)

     :else
     (ppr/ppr edges {seed-id 1.0} weight-fn
              {:alpha alpha :max-iter max-iter :tol tol}))))

(m/=> rwr [:function
           [:=> [:cat gs/Arcs :any gs/WeightFn] gs/ScoresResult]
           [:=> [:cat gs/Arcs :any gs/WeightFn gs/Opts] gs/ScoresResult]])
