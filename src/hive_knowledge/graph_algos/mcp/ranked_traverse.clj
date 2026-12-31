;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.ranked-traverse
  "MCP `kg ranked-traverse` handler — PPR-weighted neighborhood from a seed.

   Steps:
   1. BFS-bound the snapshot from :start_node up to :max_depth (default 2).
   2. Run PPR over the bounded subgraph with start_node as the only seed.
   3. Hydrate top-N (default 15)."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-knowledge.graph-algos.ranking.fuse :as fuse]
            [hive-knowledge.graph-algos.hydrate.preview :as hyd]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:const default-limit     15)
(def ^:const default-max-depth 2)

(defn- bfs-bounded
  "Collect node ids reachable from start within max-depth, plus the
   subset of edges between them. edges is a flat seq.

   Returns {:ids set :edges vec}."
  [edges start max-depth]
  (let [adj (reduce (fn [m {:keys [from to]}]
                      (-> m
                          (update from (fnil conj #{}) to)
                          (update to   (fnil conj #{}) from)))
                    {}
                    edges)]
    (loop [frontier #{start}
           seen     #{start}
           depth    0]
      (if (or (zero? (count frontier)) (>= depth max-depth))
        (let [in-set?    (fn [e] (and (contains? seen (:from e))
                                      (contains? seen (:to e))))
              kept-edges (filterv in-set? edges)]
          {:ids seen :edges kept-edges})
        (let [next-frontier (reduce (fn [acc nid]
                                      (apply conj acc (remove seen (get adj nid #{}))))
                                    #{}
                                    frontier)]
          (recur next-frontier
                 (into seen next-frontier)
                 (inc depth)))))))

(defn handle-ranked-traverse
  "Run ranked traversal. Returns Result<{:ranked vec :stats map}>."
  [{:keys [start_node max_depth limit hydrate alpha scope]
    :or   {max_depth default-max-depth
           limit     default-limit
           hydrate   :preview
           alpha     ppr/default-alpha}}]
  (cond
    (nil? start_node)
    (r/err :missing-start-node)

    :else
    (let [reader   (adapters/make-default-reader)
          weights  (adapters/make-default-weights)
          snapshot (when scope {:scope scope})
          edges    (p/-edges reader snapshot)
          {:keys [ids edges]} (bfs-bounded edges start_node max_depth)
          seeds    {start_node 1.0}
          ppr-r    (ppr/ppr edges seeds (partial p/-weight weights) {:alpha alpha})]
      (r/bind
       ppr-r
       (fn [{:keys [scores]}]
         (let [pre-rank (->> scores (sort-by val >) (take (* 3 limit)) (map first))
               hyd-r    (hyd/hydrate pre-rank hydrate)]
           (r/bind
            hyd-r
            (fn [entries]
              (let [ctx     {:tags-by-id    (into {} (map (juxt :id :tags)) entries)
                             :helpful-by-id (into {} (map (juxt :id #(or (:helpful-count %) 0))) entries)
                             :recency-by-id {}
                             :query-tags    #{}}
                    fused-r (fuse/rank (select-keys scores pre-rank) ctx)]
                (r/map-ok fused-r
                          (fn [ranked]
                            {:ranked (vec (take limit ranked))
                             :stats  {:bounded-nodes (count ids)
                                      :bounded-edges (count edges)
                                      :scored        (count scores)
                                      :hydrated      (count entries)}})))))))))))

(m/=> handle-ranked-traverse [:=> [:cat [:map]] gs/McpResult])
