;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.topic
  "MCP `kg topic` handler — tag-query → PPR seeds → fused ranking → hydration.

   Inputs (params map):
     :name        - topic / tag string (required)
     :scope       - optional scope filter (passed to reader)
     :limit       - hard cap on hydrated nodes (default 15)
     :hydrate     - :preview (default) | :full | :none
     :alpha       - PPR restart probability (default 0.15)

   Returns Result<{:ranked [...]}> via hive-dsl.result."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.ppr :as ppr]
            [hive-knowledge.graph-algos.ranking.fuse :as fuse]
            [hive-knowledge.graph-algos.hydrate.preview :as hyd]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:const default-limit 15)

(defn- parse-query-tags
  "Tokenize query string into a set of lowercased tag strings."
  [s]
  (when (and s (string? s))
    (->> (str/split s #"[\s,;]+")
         (remove str/blank?)
         (map str/lower-case)
         set)))

(defn- collect-seeds
  "Return {node-id mass} where mass=1.0 for each tag-matched node id."
  [reader snapshot tags]
  (let [ids (mapcat #(p/-node-ids-by-tag reader snapshot %) tags)]
    (zipmap (distinct ids) (repeat 1.0))))

(defn- top-n
  [ranked n]
  (vec (take n ranked)))

(defn- build-rank-context
  "Best-effort context: pulls helpful counts and tags from hydrated entries.
   When entries are missing helpful/recency data, fuse falls back to defaults."
  [entries query-tags]
  {:tags-by-id    (into {} (map (juxt :id :tags)) entries)
   :helpful-by-id (into {} (map (juxt :id #(or (:helpful-count %) 0))) entries)
   :recency-by-id {}
   :query-tags    (set query-tags)})

(defn handle-topic
  "Run topic flow. Returns Result<{:ranked vec :stats map}>."
  [{:keys [name scope limit hydrate alpha]
    :or   {limit   default-limit
           hydrate :preview
           alpha   ppr/default-alpha}}]
  (let [tags (parse-query-tags name)]
    (if (empty? tags)
      (r/err :missing-query)
      (let [reader   (adapters/make-default-reader)
            weights  (adapters/make-default-weights)
            snapshot (when scope {:scope scope})
            seeds    (collect-seeds reader snapshot tags)]
        (if (empty? seeds)
          (r/err :no-seeds {:tags tags})
          (let [edges (p/-edges reader snapshot)
                ppr-r (ppr/ppr edges seeds (partial p/-weight weights) {:alpha alpha})]
            (r/bind
             ppr-r
             (fn [{:keys [scores]}]
               (let [pre-rank (->> scores (sort-by val >) (take (* 3 limit)) (map first))
                     hyd-r    (hyd/hydrate pre-rank hydrate)]
                 (r/bind
                  hyd-r
                  (fn [entries]
                    (let [ctx     (build-rank-context entries tags)
                          fused-r (fuse/rank (select-keys scores pre-rank) ctx)]
                      (r/map-ok fused-r
                                (fn [ranked]
                                  {:ranked (top-n ranked limit)
                                   :stats  {:seeds    (count seeds)
                                            :scored   (count scores)
                                            :hydrated (count entries)}}))))))))))))))

(m/=> handle-topic [:=> [:cat [:map]] gs/McpResult])
