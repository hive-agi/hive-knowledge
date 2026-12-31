;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.explain
  "MCP `kg explain` handler — k-shortest labeled paths between two nodes.

   Inputs:
     :from  - source node id (required)
     :to    - target node id (required)
     :k     - max number of paths (default 3)
     :scope - optional scope filter

   Returns Result<{:paths [{:path :cost :pretty} ...]}>; pretty form is
   the human-readable chain `\"X :rel→ Y :rel→ Z\"`."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.yen-k-shortest :as yen]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def ^:const default-k 3)

(defn- pretty-path
  "[\"X\" :rel \"Y\" ... \"Z\"] formatted as a string."
  [path]
  (if (empty? path)
    ""
    (let [[start _ _] (first path)
          tail        (mapcat (fn [[_ rel to]] [(str " :" (name rel) "→ ") to]) path)]
      (apply str start tail))))

(defn handle-explain
  [{:keys [from to k scope]
    :or   {k default-k}}]
  (cond
    (nil? from) (r/err :missing-from)
    (nil? to)   (r/err :missing-to)
    :else
    (let [reader   (adapters/make-default-reader)
          weights  (adapters/make-default-weights)
          snapshot (when scope {:scope scope})
          edges    (p/-edges reader snapshot)
          r-paths  (yen/k-shortest edges from to k (partial p/-weight weights))]
      (r/map-ok
       r-paths
       (fn [{:keys [paths]}]
         {:paths (mapv (fn [{:keys [path cost]}]
                         {:path   path
                          :cost   cost
                          :pretty (pretty-path path)})
                       paths)})))))

(m/=> handle-explain [:=> [:cat [:map]] gs/McpResult])
