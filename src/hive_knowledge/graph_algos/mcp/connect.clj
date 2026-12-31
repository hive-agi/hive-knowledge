;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.connect
  "MCP `kg connect` handler — minimal subgraph connecting N seeds.

   Greedy approximation: pick first seed as root, run Dijkstra to every
   other seed, union edge sets. Returns the connecting subgraph + labeled
   paths; not a true Steiner tree but a fast 2-approximation."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.dijkstra :as dijk]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(defn- nodes-of-path
  [path]
  (when (seq path)
    (let [[start _ _] (first path)]
      (cons start (mapv #(nth % 2) path)))))

(defn handle-connect
  [{:keys [seeds ids scope reader]}]
  (let [seeds (or seeds ids)]
    (cond
      (or (nil? seeds) (< (count seeds) 2))
      (r/err :need-at-least-two-seeds {:seeds seeds})

      :else
      (let [reader   (or reader (adapters/make-default-reader {:strict? true}))
            snapshot (when scope {:scope scope})
            edge-read (try
                        (r/ok (p/-edges reader snapshot))
                        (catch Exception e
                          (r/err :edges-read-failed
                                 {:scope scope :message (.getMessage e)})))]
        (if (r/err? edge-read)
          edge-read
          (let [edges     (:ok edge-read)
                weights   (adapters/make-default-weights)
                weight-fn (partial p/-weight weights)
                [root & rest-seeds] seeds
                paths-r   (mapv (fn [target]
                                  (let [r (dijk/shortest-path edges root target weight-fn)]
                                    {:target target
                                     :result r}))
                                rest-seeds)
                oks       (filter #(r/ok? (:result %)) paths-r)
                missing   (mapv :target (filter #(r/err? (:result %)) paths-r))
                paths     (mapv (fn [{:keys [target result]}]
                                  (let [{:keys [path cost]} (:ok result)]
                                    {:from root :to target :path path :cost cost}))
                                oks)
                all-edges (set (mapcat :path paths))
                all-nodes (set (mapcat (fn [{:keys [path]}] (nodes-of-path path))
                                       paths))]
            (r/ok {:root        root
                   :paths       paths
                   :nodes       (vec all-nodes)
                   :edges       (vec all-edges)
                   :edges-read  (count edges)
                   :unreachable missing})))))))

(m/=> handle-connect [:=> [:cat [:map]] gs/McpResult])
