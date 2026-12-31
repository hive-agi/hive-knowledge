;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.neighbors
  "MCP `kg neighbors` handler — RWR-ranked adjacency from a seed node.

   Inputs:
     :id        - seed node id (required)
     :limit     - max hydrated results (default 10)
     :hydrate   - :preview (default) | :full | :none
     :alpha     - RWR restart prob (default 0.2)
     :scope     - optional scope filter
     :triangles - when true, attach :triangle-metrics (GAV2-1.7)

   Reuses M2 ranking fusion."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.rwr :as rwr]
            [hive-knowledge.graph-algos.algo.triangle :as tri]
            [hive-knowledge.graph-algos.ranking.fuse :as fuse]
            [hive-knowledge.graph-algos.hydrate.preview :as hyd]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn- triangle-metrics
  "Triangle count + local clustering coefficient for seed and `ids`.
   Returns Result<{:seed {..} :by-node {id {..}} :avg-coef :global-triangles}>."
  [edges weight-fn seed ids]
  (r/map-ok
   (tri/compute edges weight-fn)
   (fn [{:keys [triangles clustering-coef avg-coef global-triangles]}]
     (let [node-metric (fn [v] {:triangles       (get triangles v 0)
                                :clustering-coef (get clustering-coef v 0.0)})]
       {:seed             (node-metric seed)
        :by-node          (into {} (map (juxt identity node-metric)) ids)
        :avg-coef         avg-coef
        :global-triangles global-triangles}))))

(def ^:const default-limit 10)

(defn handle-neighbors
  [{:keys [id limit hydrate alpha scope triangles]
    :or   {limit   default-limit
           hydrate :preview
           alpha   rwr/default-alpha}}]
  (cond
    (nil? id)
    (r/err :missing-id)

    :else
    (let [reader   (adapters/make-default-reader)
          weights  (adapters/make-default-weights)
          snapshot (when scope {:scope scope})
          edges    (p/-edges reader snapshot)
          rwr-r    (rwr/rwr edges id (partial p/-weight weights) {:alpha alpha})]
      (r/bind
       rwr-r
       (fn [{:keys [scores]}]
         (let [;; Drop the seed from neighbors output.
               minus-seed (dissoc scores id)
               pre-rank   (->> minus-seed (sort-by val >) (take (* 3 limit)) (map first))
               hyd-r      (hyd/hydrate pre-rank hydrate)]
           (r/bind
            hyd-r
            (fn [entries]
              (let [ctx     {:tags-by-id    (into {} (map (juxt :id :tags)) entries)
                             :helpful-by-id (into {} (map (juxt :id #(or (:helpful-count %) 0))) entries)
                             :recency-by-id {}
                             :query-tags    #{}}
                    fused-r (fuse/rank (select-keys minus-seed pre-rank) ctx)]
                (r/bind fused-r
                        (fn [ranked]
                          (let [top  (vec (take limit ranked))
                                base {:seed   id
                                      :ranked top
                                      :stats  {:scored   (count minus-seed)
                                               :hydrated (count entries)}}]
                            (if-not triangles
                              (r/ok base)
                              (r/map-ok (triangle-metrics edges (partial p/-weight weights) id (map :id top))
                                        #(assoc base :triangle-metrics %)))))))))))))))

(m/=> handle-neighbors [:=> [:cat [:map]] gs/McpResult])
