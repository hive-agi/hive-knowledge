;; Copyright 2026 Pedro Branquinho
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.recall
  "MCP entrypoint for PPR-seeded structural recall (GAV2-X.1).

   Given a set of seed memory IDs, runs Personalized PageRank over the full
   KG snapshot and returns top-N memories ranked by structural proximity.

   This is the counterpart to semantic (vector) memory search:
     - Vector search recalls by embedding cosine.
     - PPR recall surfaces entries reachable through KG edge structure
       (depends-on, refines, implements, …).

   Use case: 'given these 3 axioms I care about, what's structurally
   adjacent — not just textually similar.'

   Differs from `mcp/ranked-traverse` in two ways:
   1. Multi-seed (ranked-traverse is single-seed).
   2. No BFS bound — recall wants long-range mass diffusion.

   Returns Result<{:ranked vec :stats map}>."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-knowledge.graph-algos.hydrate.preview :as hyd]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:const default-limit  20)
(def ^:const default-alpha  0.15)

(defn- coerce-seeds
  "Accept seeds as either a coll of ids (uniform mass 1.0 each) or a map
   of {id mass}. Returns {id mass}; nil/empty → nil."
  [seeds]
  (cond
    (or (nil? seeds) (and (coll? seeds) (empty? seeds))) nil
    (map? seeds) seeds
    (coll? seeds) (zipmap seeds (repeat 1.0))
    :else nil))

(defn handle-recall
  "PPR-seeded structural recall over the KG.

   Params:
     :seeds          - seq of seed memory IDs OR {id mass}; REQUIRED
     :limit          - max results (default 20)
     :alpha          - PPR restart (default 0.15)
     :exclude-seeds? - drop seed IDs from output (default true)
     :hydrate        - :preview | :id-only (default :preview)
     :scope          - project scope (optional)

   Returns Result<{:ranked [{:id :score (:preview)} ...]
                   :stats  {:iters :converged? :scored}}>."
  [{:keys [seeds limit alpha exclude-seeds? hydrate scope]
    :or   {limit          default-limit
           alpha          default-alpha
           exclude-seeds? true
           hydrate        :preview}}]
  (let [seed-map (coerce-seeds seeds)]
    (cond
      (nil? seed-map)
      (r/err :missing-seeds)

      :else
      (let [reader   (adapters/make-default-reader)
            weights  (adapters/make-default-weights)
            snapshot (when scope {:scope scope})
            edges    (p/-edges reader snapshot)
            seed-ids (set (keys seed-map))
            ppr-r    (ppr/ppr edges seed-map (partial p/-weight weights)
                              {:alpha alpha})]
        (r/bind
         ppr-r
         (fn [{:keys [scores iters converged?]}]
           (let [filtered (if exclude-seeds?
                            (apply dissoc scores seed-ids)
                            scores)
                 top-ids  (->> filtered
                               (sort-by val >)
                               (take limit)
                               (mapv first))]
             (if (= :id-only hydrate)
               (r/ok {:ranked (mapv (fn [id] {:id id :score (get scores id)})
                                    top-ids)
                      :stats {:iters iters
                              :converged? converged?
                              :scored (count scores)
                              :seeds (count seed-map)}})
               (r/bind (hyd/hydrate top-ids hydrate)
                       (fn [entries]
                         (let [by-id (into {} (map (juxt :id identity)) entries)]
                           (r/ok {:ranked (mapv (fn [id]
                                                  (merge
                                                   {:id id :score (get scores id)}
                                                   (select-keys (get by-id id)
                                                                [:preview :tags])))
                                                top-ids)
                                  :stats {:iters iters
                                          :converged? converged?
                                          :scored (count scores)
                                          :hydrated (count entries)
                                          :seeds (count seed-map)}}))))))))))))

(m/=> handle-recall [:=> [:cat [:map]] gs/McpResult])
