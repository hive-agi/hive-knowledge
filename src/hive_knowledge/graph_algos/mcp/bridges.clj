;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.bridges
  "MCP `kg bridges` handler — bridge edges + cut vertices in the KG graph.

   Bridge      = edge whose removal disconnects the graph.
   Cut vertex  = node whose removal disconnects the graph.

   On-demand computation (no synth loop) — bridges are cheap O(V+E) and
   the result is rarely needed at scale. Caller supplies snapshot + weights;
   defaults wire to DatahikeKgReader + DefaultEdgeWeights.

   Carto detector :detect/bridge-namespace consumes the same fn via
   register! in the detectors registry (separate kanban)."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.bridges :as bridges]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn handle-bridges
  "Compute bridges + cut vertices.

   opts (all optional):
     :reader   IKgReader   default DatahikeKgReader
     :weights  IEdgeWeights default DefaultEdgeWeights
     :snapshot opaque       default nil (reader treats as 'current')
     :limit    long         max bridges in response (default 100)"
  ([] (handle-bridges {}))
  ([{:keys [reader weights snapshot limit]
     :or   {limit 100}}]
   (let [reader  (or reader  (adapters/make-default-reader))
         weights (or weights (adapters/make-default-weights))
         edges   (p/-edges reader snapshot)
         result  (bridges/detect edges (partial p/-weight weights))]
     (if (r/err? result)
       result
       (let [{:keys [bridges cut-vertices components]} (:ok result)]
         (r/ok {:bridges      (vec (take limit bridges))
                :bridge-count (count bridges)
                :cut-vertices (vec (take limit cut-vertices))
                :cut-count    (count cut-vertices)
                :components   components}))))))

(m/=> handle-bridges [:function
                      [:=> [:cat] gs/McpResult]
                      [:=> [:cat [:map]] gs/McpResult]])
