;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.algo.label-propagation
  "Streaming community detection via jgrapht LabelPropagationClustering.

   O(m) per iteration — cheap baseline for live cluster ID during memory
   ingest. Louvain/Leiden run nightly to canonicalise. Each node adopts
   the majority label of its neighbors; ties broken randomly (deterministic
   with seed). Converges when no label changes.

   Output shape matches louvain/detect-communities so this is a drop-in
   alternative ICommunities backend."
  (:require [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [hive-knowledge.graph-algos.schema :as gs]
            [malli.core :as m])
  (:import [org.jgrapht.alg.clustering LabelPropagationClustering]
           [org.jgrapht.graph AsUndirectedGraph]
           [java.util Random]))

(def ^:const default-max-iter 50)

(defn detect-communities
  "Returns Result<{:labels {node-id community-id} :communities int :iters int}>.

   opts:
     :max-iter long — default 50
     :seed     long — RNG seed; default 42 for determinism"
  ([edges weight-fn]
   (detect-communities edges weight-fn nil))
  ([edges weight-fn {:keys [max-iter seed]
                     :or   {max-iter default-max-iter
                            seed     42}}]
   (r/rescue (r/err :label-prop/compute-failed)
     (let [directed   (adapters/edges->jgrapht edges weight-fn)
           undirected (AsUndirectedGraph. directed)
           clustering (LabelPropagationClustering. undirected
                                                  (int max-iter)
                                                  (Random. (long seed)))
           result     (.getClustering clustering)
           clusters   (.getClusters result)
           labels     (into {}
                            cat
                            (map-indexed
                             (fn [idx cluster]
                               (map (fn [v] [v idx]) cluster))
                             clusters))]
       (r/ok {:labels      labels
              :communities (count clusters)
              :iters       (int max-iter)
              :algo        :label-propagation})))))

(m/=> detect-communities [:function
                          [:=> [:cat gs/Arcs gs/WeightFn] gs/LabelPropResult]
                          [:=> [:cat gs/Arcs gs/WeightFn gs/Opts] gs/LabelPropResult]])
