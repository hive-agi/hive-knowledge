;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.collectors.semantic
  "ACL: vector index → semantic seeds for spreading activation.

   Queries both code index (Proximum HNSW for source code) and
   memory index (Proximum HNSW for KG entries) to find semantically
   relevant seed nodes.

   IO boundary: queries vector indices.
   Graceful degradation: returns empty when indices not initialized.

   Reuses: :ci/search (code-index/search-code), :sg/seeds (vector.index/search-similar)"
  (:require [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Requiring-Resolve Helpers
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ns/dependency-unavailable {:symbol sym})))

;; =============================================================================
;; Code Index Search
;; =============================================================================

(defn- search-code-index
  "Search the code index for functions/files matching query.
   Returns [{:id str :score float :meta map}]."
  [query limit]
  (if-let [search-code (:ok (resolve-api! 'hive-knowledge.vector.code-index/search-code))]
    (r/guard Exception []
             (let [results (search-code query limit)]
               (if (sequential? results)
                 (vec results)
                 [])))
    []))

;; =============================================================================
;; Memory Index Search
;; =============================================================================

(defn- search-memory-index
  "Search the memory vector index for similar KG entries.
   Returns [{:id str :score float}]."
  [query limit]
  (if-let [search-similar (:ok (resolve-api! 'hive-knowledge.vector.index/search-similar))]
    (r/guard Exception []
             (let [results (search-similar query limit)]
               (if (sequential? results)
                 (vec results)
                 [])))
    []))

;; =============================================================================
;; Public API
;; =============================================================================

(defn collect-semantic
  "Collect semantic seeds from vector indices.

   Queries both code and memory indices with the seed query,
   returning combined results sorted by score.

   Input:  Seed map
   Output: {:code-matches  [{:id :score :meta}]
            :memory-seeds  [{:id :score}]
            :seed-scores   {node-id score} — ready for activation}"
  [seed]
  (let [query (:query seed)
        depth-k (case (:depth seed)
                  :shallow 5
                  :deep    20
                  10) ; :medium default

        code-matches  (search-code-index query depth-k)
        memory-seeds  (search-memory-index query depth-k)

        ;; Build unified seed scores for spreading activation
        ;; Memory seeds map directly to KG node IDs
        seed-scores (into {}
                          (concat
                           (->> memory-seeds
                                (map (fn [{:keys [id score]}]
                                       [id (or score 0.5)])))
                           ;; Code matches may not map to KG nodes,
                           ;; but include ones that look like entry IDs
                           (->> code-matches
                                (filter #(re-matches #"^[0-9a-f-]{20,}.*" (str (:id %))))
                                (map (fn [{:keys [id score]}]
                                       [id (or score 0.3)])))))]
    (log/debug "semantic collector:" (count code-matches) "code,"
               (count memory-seeds) "memory," (count seed-scores) "seeds")
    {:code-matches code-matches
     :memory-seeds memory-seeds
     :seed-scores  seed-scores}))

(m/=> collect-semantic [:=> [:cat :any]
                        [:map
                         [:code-matches [:vector :map]]
                         [:memory-seeds [:vector :map]]
                         [:seed-scores [:map-of :any :double]]]])
