;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.shape
  "Graph-shape + topology composites — explore (semantic search + edge
   counts), neighborhood (single-node rich context), orient (overall
   relation / hub overview).

   Uses lookup primitives for the node/edge layer and, in the case of
   explore, requiring-resolves the vectordb facade so the KG stays
   layer-pure."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [clojure.string :as str]
            [hive-knowledge.graph.edge-reader :as er]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

;; =============================================================================
;; explore — topic-based KG entry point
;; =============================================================================

(defn- content-fingerprint
  "Hash a node by content + type + tags for dedup. Falls back to id when
   the node preview lookup misses, so distinct unknown ids never collide.

   Used by `handle-explore` to suppress near-identical hits across
   commits/branches (audit kanban 20260429203452: 10 copies of
   MemorySearchSemanticParams returned for one query)."
  [{:keys [id type tags preview content]}]
  (let [body (or content preview "")
        kind (or type "unknown")
        tagstr (str/join "·" (sort (or tags [])))]
    (if (str/blank? body)
      (str "id:" id)
      (str (hash [body kind tagstr])))))

(defn- dedup-by-content
  "Collapse near-identical enriched results, keeping the closest match
   per content fingerprint. Returns

     {:results   [...]                ; deduped, original order preserved
      :suppressed N                   ; total dupes hidden
      :groups    {fingerprint count}} ; for diagnostic surface"
  [enriched-results]
  (let [groups (group-by content-fingerprint enriched-results)
        ;; For each group, prefer smallest :distance (best similarity)
        winners (mapv (fn [[_fp grp]]
                        (let [winner (apply min-key
                                            #(or (:distance %) Double/POSITIVE_INFINITY)
                                            grp)]
                          (cond-> winner
                            (> (count grp) 1)
                            (assoc :duplicates (dec (count grp))))))
                      groups)
        ;; Preserve original input order using the first-seen index per fp
        first-idx (into {} (map-indexed (fn [i r] [(content-fingerprint r) i])
                                        enriched-results))
        ordered  (vec (sort-by #(get first-idx (content-fingerprint %)) winners))
        suppressed (- (count enriched-results) (count winners))]
    {:results    ordered
     :suppressed suppressed
     :group-sizes (into (sorted-map)
                        (map (fn [[fp grp]] [fp (count grp)]))
                        groups)}))

(defn handle-explore
  "Semantic search → KG-enriched results with edge counts.
   Lightweight 'I want to learn about X' entry point.

   Near-identical hits (same content + type + tags across commits or
   branches) are deduped via content fingerprint. The closest match
   wins; the suppressed count is surfaced as `:duplicates-suppressed`
   so the caller knows the corpus had more matches than the visible list.

   Params: query (required), scope, limit (default 10)"
  [{:keys [query scope limit]}]
  (if (str/blank? query)
    (lookup/error-result "query is required")
    (let [limit     (or limit 10)
          search-fn (lookup/try-resolve 'hive-mcp.vectordb.facade/search-similar)]
      (if-not search-fn
        (lookup/error-result "vectordb search not available")
        (let [raw-results (if scope
                            (search-fn query :limit limit :project-ids [scope])
                            (search-fn query :limit limit))
              enriched (mapv (fn [result]
                               (let [id    (:id result)
                                     edges (lookup/adjacent-edges id :both)
                                     prev  (lookup/node-preview id)]
                                 (merge (or prev {:id id :type "unknown" :tags [] :preview ""})
                                        {:edge-count (count edges)
                                         :distance   (:distance result)})))
                             raw-results)
              {:keys [results suppressed]} (dedup-by-content enriched)]
          (lookup/text-result
           (cond-> {:command      "explore"
                    :query        query
                    :result-count (count results)
                    :results      results}
             (pos? suppressed)
             (assoc :duplicates-suppressed suppressed))))))))

;; =============================================================================
;; neighborhood — rich single-node context
;; =============================================================================

(defn handle-neighborhood
  "Single node → full content + edges grouped by relation with neighbor previews.
   Replaces the expand → summarize dance.

   Params: node_id (required), direction (default :both), limit (default 15)"
  [{:keys [node_id direction limit]}]
  (if (str/blank? node_id)
    (lookup/error-result "node_id is required")
    (let [dir-kw (or direction :both)
          lim    (or limit 15)
          entry  (lookup/get-entry node_id)]
      (if-not entry
        (lookup/error-result (str "Node not found: " node_id))
        (let [edges   (lookup/adjacent-edges node_id dir-kw)
              grouped (group-by :kg-edge/relation edges)
              relations
              (into {}
                    (map (fn [[rel rel-edges]]
                           (let [neighbor-ids (mapv #(lookup/edge->neighbor % node_id) rel-edges)]
                             [rel
                              (if (= rel :co-accessed)
                                {:count (count rel-edges)
                                 :top-3 (vec (take 3 neighbor-ids))}
                                {:count (count rel-edges)
                                 :nodes (vec (take lim
                                                   (keep (fn [e]
                                                           (let [nid  (lookup/edge->neighbor e node_id)
                                                                 prev (lookup/node-preview nid)]
                                                             (cond-> (merge (or prev {:id nid})
                                                                            {:confidence (:kg-edge/confidence e)})
                                                               ;; open :relates edges carry a free-text predicate
                                                               (:kg-edge/predicate e)
                                                               (assoc :predicate (:kg-edge/predicate e)))))
                                                         rel-edges)))})]))
                         grouped))
              content (or (:content entry) "")]
          (lookup/text-result {:command     "neighborhood"
                               :node        {:id      node_id
                                             :type    (or (:type entry) "unknown")
                                             :tags    (vec (take 5 (or (:tags entry) [])))
                                             :content content}
                               :relations   relations
                               :total-edges (count edges)}))))))

;; =============================================================================
;; orient — lightweight graph orientation
;; =============================================================================

(defn handle-orient
  "Quick graph orientation: relation counts + top-connected hub previews.
   Much lighter than digest (no clustering/label propagation).

   Params: scope (optional), limit (default 10). With a scope the scope's
   edges are read by index; without one, a bounded sample of
   `er/default-unscoped-limit` edges is (reported as :sampled? true)."
  [{:keys [scope limit]}]
  (let [lim       (or limit 10)
        edges     (or (er/scoped-or-capped scope) [])
        ;; Count by relation type
        by-relation (into (sorted-map)
                          (map (fn [[rel es]] [rel (count es)])
                               (group-by :kg-edge/relation edges)))
        ;; Build degree map
        degree-map (reduce (fn [acc edge]
                             (let [from (:kg-edge/from edge)
                                   to   (:kg-edge/to edge)]
                               (-> acc
                                   (update from (fnil inc 0))
                                   (update to (fnil inc 0)))))
                           {}
                           edges)
        ;; Top hubs
        top-hubs (->> degree-map
                      (sort-by val >)
                      (take lim)
                      (mapv (fn [[id degree]]
                              (merge (or (lookup/node-preview id) {:id id})
                                     {:degree degree}))))]
    (lookup/text-result (cond-> {:command     "orient"
                                 :scope       (or scope "all")
                                 :total-edges (count edges)
                                 :by-relation by-relation
                                 :hubs        top-hubs}
                          (and (nil? scope)
                               (>= (count edges) er/default-unscoped-limit))
                          (assoc :sampled? true)))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> handle-explore [:=> [:cat gs/ExploreParams] gs/McpText])
(m/=> handle-neighborhood [:=> [:cat gs/NeighborhoodParams] gs/McpText])
(m/=> handle-orient [:=> [:cat gs/OrientParams] gs/McpText])
