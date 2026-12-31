;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.bridges
  "Bridges + cut vertices (articulation points) via jgrapht.

   Bridge       = edge whose removal increases the number of connected
                  components. Refactor landmine / KG anchor.
   Cut vertex   = node whose removal disconnects the graph. Tarjan-style
                  articulation point.

   jgrapht's BiconnectivityInspector operates on undirected graphs. We
   project the (potentially-directed) edge multigraph into an undirected
   view via AsUndirectedGraph before inspecting."
  (:require [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import [org.jgrapht.alg.connectivity BiconnectivityInspector]
           [org.jgrapht.graph AsUndirectedGraph]))

(defn detect
  "Find bridges + cut vertices in the edge graph.

   Returns Result<{:bridges      [{:from :to :weight}]
                   :cut-vertices [node-id ...]
                   :components   int}>."
  ([edges weight-fn]
   (detect edges weight-fn nil))
  ([edges weight-fn _opts]
   (r/rescue (r/err :bridges/detect-failed)
     (let [directed      (adapters/edges->jgrapht edges weight-fn)
           undirected    (AsUndirectedGraph. directed)
           inspector     (BiconnectivityInspector. undirected)
           bridge-edges  (.getBridges inspector)
           cut-vertices  (.getCutpoints inspector)
           components    (.. inspector (getConnectedComponents) size)
           bridges
           (->> bridge-edges
                (map (fn [e]
                       {:from   (.getEdgeSource undirected e)
                        :to     (.getEdgeTarget undirected e)
                        :weight (.getEdgeWeight undirected e)}))
                vec)]
       (r/ok {:bridges      bridges
              :cut-vertices (vec cut-vertices)
              :components   components})))))

(m/=> detect [:function
              [:=> [:cat gs/Arcs gs/WeightFn] gs/BridgesResult]
              [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/BridgesResult]])
