;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.subgraph
  "Semantic subgraph extraction — IO orchestrator.

   Pipeline: SEED -> ACTIVATE -> THRESHOLD -> CLUSTER -> SYNTHESIZE

   1. Vector search (proximum) -> seed node IDs with scores
   2. Fetch KG edges for neighborhood (datahike query)
   3. Build weighted adjacency
   4. Run spreading activation
   5. Threshold + cluster
   6. Return coherent subgraph

   Follows structural/core.clj pattern: IO boundary delegates to
   pure calculations in graph/activation.clj.

   Registry keys: :sg/extract (extract-subgraph)"
  (:require [hive-knowledge.graph.activation :as act]
            [hive-knowledge.vector.index :as vidx]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]))

;; =============================================================================
;; KG Edge Fetching (IO)
;; =============================================================================

(defn- fetch-kg-edges
  "Edges within bounded hops of `seed-ids`, optionally kept to `scope`.
   Returns edge collection or empty vector."
  [seed-ids scope]
  (try
    (er/neighborhood-edges seed-ids {:scope scope})
    (catch Exception e
      (log/warn "Failed to fetch KG edges:" (.getMessage e))
      [])))

(defn- fetch-node-content
  "Fetch content for a set of node IDs from chroma.
   Returns {node-id {:content str :type kw :tags vec}}."
  [node-ids]
  (rescue {}
    (when-let [get-entry (requiring-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
          (into {}
                (keep (fn [nid]
                        (when-let [entry (get-entry nid)]
                          [nid (select-keys entry [:content :type :tags :scope])])))
                node-ids))))

;; =============================================================================
;; Subgraph Synthesis (Pure-ish — string formatting only)
;; =============================================================================

(defn- synthesize-summary
  "Generate a narrative summary from subgraph data."
  [{:keys [query nodes clusters active-edges]}]
  (let [n-nodes (count nodes)
        n-edges (count active-edges)
        n-clusters (count clusters)
        top-nodes (->> nodes
                       (sort-by :score >)
                       (take 5)
                       (map :id))
        cluster-summaries (->> clusters
                               (take 3)
                               (map (fn [{:keys [cluster-id size]}]
                                      (format "cluster '%s' (%d nodes)" cluster-id size))))]
    (str/join "\n"
              (cond-> [(format "Semantic subgraph for '%s': %d nodes, %d edges, %d clusters."
                               query n-nodes n-edges n-clusters)]
                (seq top-nodes)
                (conj (str "Top activated: " (str/join ", " top-nodes)))
                (seq cluster-summaries)
                (conj (str "Clusters: " (str/join "; " cluster-summaries)))))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn extract-subgraph
  "Extract a semantically coherent subgraph seeded by a natural language query.

   Pipeline:
   1. Vector search -> seed nodes with similarity scores
   2. Fetch KG edges (all or scoped)
   3. Build weighted adjacency from edges
   4. Spreading activation from seed nodes
   5. Fetch node content (provides scope per node)
   6. Cluster activated nodes — sharded per scope when scope info present,
      falls back to global label-propagation otherwise
   7. Extract active edges
   8. Synthesize summary

   Input:
     {:keys [query scope seed-k damping max-iterations min-activation max-nodes]}
       query          - natural language query (required)
       scope          - project-id scope filter (optional)
       seed-k         - number of vector search seeds (default: 10)
       damping        - activation decay per hop (default: 0.85)
       max-iterations - convergence limit (default: 20)
       min-activation - pruning threshold (default: 0.1)
       max-nodes      - hard cap on result nodes (default: 50)

   Output:
     {:nodes    [{:id str :score float :content str :type kw :tags vec :scope str} ...]
      :edges    [{:from :to :relation :confidence :activation-from :activation-to} ...]
      :clusters [{:cluster-id str :scope str-or-keyword :nodes [...] :size int} ...]
      :summary  str
      :stats    {:seed-count int :activated-count int :edge-count int :cluster-count int}}

   Registry key: :sg/extract"
  [{:keys [query scope seed-k damping max-iterations min-activation max-nodes]
    :or {seed-k 10 damping 0.85 max-iterations 20 min-activation 0.1 max-nodes 50}
    :as params}]
  (when-not query
    (throw (ex-info "query is required for subgraph extraction" {:params params})))

  (try
    (let [seeds-raw (vidx/search-similar query seed-k)
          _ (log/debug "Subgraph seeds:" (count seeds-raw) "from query" query)
          seeds (into {} (map (fn [{:keys [id score]}] [id score]) seeds-raw))]

      (if (empty? seeds)
        {:nodes [] :edges [] :clusters [] :summary "No matching entries found."
         :stats {:seed-count 0 :activated-count 0 :edge-count 0 :cluster-count 0}}

        (let [edges (fetch-kg-edges (keys seeds) scope)
              _ (log/debug "Fetched" (count edges) "KG edges for subgraph")

              adjacency (act/build-weighted-adjacency edges)

              activation-opts {:damping damping
                               :max-iterations max-iterations
                               :min-activation min-activation
                               :max-nodes max-nodes}
              activation-map (act/activate adjacency seeds activation-opts)
              _ (log/debug "Activation produced" (count activation-map) "active nodes")

              node-content (fetch-node-content (keys activation-map))

              node->scope (into {}
                                (keep (fn [[nid {:keys [scope]}]]
                                        (when scope [nid scope])))
                                node-content)

              clusters (if (seq node->scope)
                         (act/group-clusters-by-scope adjacency activation-map node->scope)
                         (act/group-clusters adjacency activation-map))

              active-edges (act/extract-active-edges edges activation-map)

              nodes (->> activation-map
                         (map (fn [[nid score]]
                                (merge {:id nid :score score}
                                       (get node-content nid {}))))
                         (sort-by :score >)
                         vec)

              summary (synthesize-summary {:query query
                                           :nodes nodes
                                           :clusters clusters
                                           :active-edges active-edges})]
          {:nodes nodes
           :edges active-edges
           :clusters clusters
           :summary summary
           :stats {:seed-count (count seeds)
                   :activated-count (count activation-map)
                   :edge-count (count active-edges)
                   :cluster-count (count clusters)}})))
    (catch Exception e
      (log/error "Subgraph extraction failed:" (.getMessage e))
      {:error (.getMessage e)
       :nodes [] :edges [] :clusters []
       :stats {:seed-count 0 :activated-count 0 :edge-count 0 :cluster-count 0}})))
(m/=> extract-subgraph
  [:=> [:cat [:map
              [:query {:optional true} [:maybe :string]]
              [:scope {:optional true} :any]
              [:seed-k {:optional true} :int]
              [:damping {:optional true} :double]
              [:max-iterations {:optional true} :int]
              [:min-activation {:optional true} :double]
              [:max-nodes {:optional true} :int]]]
   [:map
    [:nodes [:sequential :map]]
    [:edges [:sequential :map]]
    [:clusters [:sequential :map]]
    [:error {:optional true} :string]
    [:summary {:optional true} :string]
    [:stats [:map
             [:seed-count :int]
             [:activated-count :int]
             [:edge-count :int]
             [:cluster-count :int]]]]])
