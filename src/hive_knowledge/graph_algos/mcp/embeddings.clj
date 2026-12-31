;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph-algos.mcp.embeddings
  "MCP `kg embeddings` handler — compute/query Node2Vec embeddings.

   Subcommands:
     :compute      → run node2vec/embed over current KG snapshot
     :nearest :id  → top-n nearest neighbors by embedding cosine
     :status       → cache state (computed?, dim, node-count, age)

   Embeddings cache in-memory (atom). Recompute via :compute to refresh."
  (:require [hive-knowledge.graph-algos.protocols :as p]
            [hive-knowledge.graph-algos.algo.node2vec :as n2v]
            [hive-knowledge.graph-algos.adapters.default :as adapters]
            [hive-dsl.result :as r]
            [malli.core :as m]
            [hive-knowledge.graph-algos.schema :as gs]))

(def embedding-store
  "Cached embeddings: {:embeddings {id ^doubles} :dim long :computed-at inst :nodes long}."
  (atom nil))

(def ^:const max-embedding-nodes
  "Heap guard for :compute — node2vec's PPMI buffer is a DENSE n×n
   double[] (8·n² bytes: n=10k → 800MB, n=30k → 7.2GB). Refuse above
   this cap instead of OOMing the JVM."
  10000)

(defn- now-inst []
  (java.util.Date.))

(defn- distinct-node-count
  "Count distinct node ids touched by the edge seq."
  [edges]
  (count (into #{}
               (comp (mapcat (juxt :from :to))
                     (remove nil?))
               edges)))

(defn handle-compute
  "Run node2vec/embed and cache. Returns Result with stats.
   Refuses graphs above `max-embedding-nodes` (dense n² PPMI buffer)."
  [{:keys [walks-per-node walk-length window dim seed]
    :or   {walks-per-node 10 walk-length 40 window 5 dim 64 seed 42}}]
  (let [reader  (adapters/make-default-reader)
        weights (adapters/make-default-weights)
        edges   (p/-edges reader nil)
        n       (distinct-node-count edges)
        result  (if (> n max-embedding-nodes)
                  (r/err :embeddings/graph-too-large
                         {:nodes n :cap max-embedding-nodes})
                  (n2v/embed edges
                             (partial p/-weight weights)
                             {:walks-per-node walks-per-node
                              :walk-length    walk-length
                              :window         window
                              :dim            dim
                              :seed           seed}))]
    (if (r/err? result)
      result
      (let [{:keys [embeddings dim nodes walks]} (:ok result)]
        (reset! embedding-store
                {:embeddings  embeddings
                 :dim         dim
                 :nodes       nodes
                 :walks       walks
                 :computed-at (now-inst)})
        (r/ok {:dim dim :nodes nodes :walks walks})))))

(m/=> handle-compute [:=> [:cat [:map]] gs/McpResult])

(defn handle-nearest
  [{:keys [id n] :or {n 10}}]
  (cond
    (nil? id)
    (r/err :missing-id)

    (nil? @embedding-store)
    (r/err :embeddings-not-computed
           {:hint "Call handle-compute first."})

    :else
    (r/ok {:id        id
           :neighbors (n2v/nearest-neighbors (:embeddings @embedding-store) id n)})))

(m/=> handle-nearest [:=> [:cat [:map]] gs/McpResult])

(defn handle-status
  [_]
  (if-let [cache @embedding-store]
    (r/ok (select-keys cache [:dim :nodes :walks :computed-at]))
    (r/ok {:computed? false})))

(m/=> handle-status [:=> [:cat :any] gs/McpResult])

(defn handle-embeddings
  "Dispatch entrypoint."
  [{:keys [op] :as args}]
  (case op
    :compute (handle-compute (dissoc args :op))
    :nearest (handle-nearest (dissoc args :op))
    :status  (handle-status  (dissoc args :op))
    (r/err :unknown-op {:op op :supported #{:compute :nearest :status}})))

(m/=> handle-embeddings [:=> [:cat [:map]] gs/McpResult])
