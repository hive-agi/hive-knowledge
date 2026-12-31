;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.link-predict
  "MCP `kg link-predict` handler — suggest missing KG edges via topology.

   Subcommands:
     :for-node :id   → rank candidates for one node
     :all            → global sweep, top-N candidates

   Destructive-guard: this NEVER writes KG edges. Output is suggestions
   only. Caller/curator promotes manually via mcp__hive__memory kg edge."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.link-prediction :as lp]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn- defaults []
  {:reader  (adapters/make-default-reader)
   :weights (adapters/make-default-weights)})

(defn handle-for-node
  [{:keys [id limit score] :or {limit 20 score :jaccard}}]
  (cond
    (nil? id)
    (r/err :missing-id)

    :else
    (let [{:keys [reader weights]} (defaults)
          edges (p/-edges reader nil)]
      (lp/predict-for-node edges
                           (partial p/-weight weights)
                           id
                           {:limit limit :score score}))))

(m/=> handle-for-node [:=> [:cat [:map]] gs/McpResult])

(defn handle-all
  [{:keys [per-node max-total score]
    :or   {per-node 5 max-total 1000 score :jaccard}}]
  (let [{:keys [reader weights]} (defaults)
        edges (p/-edges reader nil)]
    (lp/predict-all edges
                    (partial p/-weight weights)
                    {:per-node per-node :max-total max-total :score score})))

(m/=> handle-all [:=> [:cat [:map]] gs/McpResult])

(defn handle-link-predict
  [{:keys [op] :as args}]
  (case op
    :for-node (handle-for-node (dissoc args :op))
    :all      (handle-all      (dissoc args :op))
    (r/err :unknown-op {:op op :supported #{:for-node :all}})))

(m/=> handle-link-predict [:=> [:cat [:map]] gs/McpResult])
