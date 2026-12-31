;; Copyright 2026 Pedro Branquinho
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.impact-weighted
  "PageRank-weighted impact analysis (GAV2-X.2).

   The legacy `impact-analysis` (hive-mcp.knowledge-graph.queries) returns
   counts of dependent nodes via BFS — every reachable node weighs the same.
   That under-reports impact when blast-radius hits a high-centrality node
   (an axiom, a keystone decision) and over-reports when it spreads through
   leaf nodes that nothing else depends on.

   This ns runs a Personalized PageRank seeded at the change-target node and
   returns:
     - :weighted-impact-score - sum of PPR scores excluding self
     - :top-affected          - ranked vec of {:id :score}
     - :stats                 - {:scored :iters :converged?}

   Use case: 'if I change axiom X, what's the importance-weighted blast
   radius — not just how many nodes touch it.'"
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:const default-limit 15)
(def ^:const default-alpha 0.15)

(defn handle-impact-weighted
  "PageRank-weighted impact analysis.

   Params:
     :node-id    - target node (REQUIRED)
     :limit      - top-K affected nodes returned (default 15)
     :alpha      - PPR restart probability (default 0.15)
     :scope      - project scope (optional snapshot pin)

   Returns Result<{:weighted-impact-score double
                   :top-affected          [{:id :score} ...]
                   :stats                 {:scored :iters :converged?}}>."
  [{:keys [node-id limit alpha scope]
    :or   {limit default-limit
           alpha default-alpha}}]
  (cond
    (nil? node-id)
    (r/err :missing-node-id)

    :else
    (let [reader   (adapters/make-default-reader)
          weights  (adapters/make-default-weights)
          snapshot (when scope {:scope scope})
          edges    (p/-edges reader snapshot)
          seeds    {node-id 1.0}
          ppr-r    (ppr/ppr edges seeds (partial p/-weight weights)
                            {:alpha alpha})]
      (r/bind
       ppr-r
       (fn [{:keys [scores iters converged?]}]
         (let [without-self  (dissoc scores node-id)
               weighted-sum  (reduce + 0.0 (vals without-self))
               top-affected  (->> without-self
                                  (sort-by val >)
                                  (take limit)
                                  (mapv (fn [[id s]] {:id id :score (double s)})))]
           (r/ok {:weighted-impact-score (double weighted-sum)
                  :top-affected          top-affected
                  :stats {:scored      (count scores)
                          :iters       iters
                          :converged?  converged?}})))))))

(m/=> handle-impact-weighted [:=> [:cat [:map]] gs/McpResult])
