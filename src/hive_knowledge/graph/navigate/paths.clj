;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.paths
  "Path-based composite navigation — relate (A→B with previews) and
   deep-explore (NL query → nearest node → structural BFS + content).

   Composites that wire together traverse + lookup primitives so
   single-shot agent calls replace the multi-step dance."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [hive-knowledge.graph.navigate.traverse :as traverse]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

;; =============================================================================
;; relate — connection finder with context
;; =============================================================================

(defn path-edge-views
  "Enrich core path edges by their ids at each hop. Adjacent is an injected
   lookup port; unmatched (or id-less) edges retain the core response verbatim."
  [path-ids edges adjacent]
  (mapv (fn [from edge]
          (if-let [full-edge (when-let [edge-id (:kg-edge/id edge)]
                              (some #(when (= (:kg-edge/id %) edge-id) %)
                                    (adjacent from :both)))]
            (merge edge (select-keys (lookup/edge->node-view full-edge from)
                                     [:node-id :predicate]))
            edge))
        path-ids edges))

(defn handle-relate
  "Find path between two nodes, enriched with previews.
   Single call replaces the path → summarize dance.

   Params: from_node (required), to_node (required)"
  [{:keys [from_node to_node]}]
  (if (or (str/blank? from_node) (str/blank? to_node))
    (lookup/error-result "from_node and to_node are required")
    (let [core-result (lookup/proxy-to-core {:command "path"
                                             :from_node from_node
                                             :to_node to_node})
          parsed      (some-> core-result :text lookup/from-json)]
      (if (or (nil? parsed) (:error parsed))
        core-result
        (if-not (:path-exists parsed)
          (lookup/text-result {:command     "relate"
                               :from        from_node
                               :to          to_node
                               :path-exists false
                               :message     "No path found between nodes"})
          (let [path-ids (:path parsed)
                enriched (mapv (fn [id]
                                 (or (lookup/node-preview id) {:id id}))
                               path-ids)
                ;; Core path edges only carry id/relation/confidence. Rehydrate by
                ;; id at each hop so parallel edges retain their own predicate.
                edges (path-edge-views path-ids (:edges parsed) lookup/adjacent-edges)]
            (lookup/text-result {:command     "relate"
                                 :from        from_node
                                 :to          to_node
                                 :path-exists true
                                 :path        enriched
                                 :edges       edges
                                 :length      (:length parsed)})))))))

;; =============================================================================
;; deep-explore — NL query → nearest node → structural BFS with content
;; =============================================================================

(declare handle-explore-fallback)

(defn- explore-via-shape
  "Resolve hive-knowledge.graph.navigate.shape/handle-explore at call time
   to avoid a compile-time cycle paths ↔ shape. Returns a text-result."
  [params]
  (if-let [f (requiring-resolve 'hive-knowledge.graph.navigate.shape/handle-explore)]
    (f params)
    (lookup/error-result "shape/handle-explore not available")))

(defn handle-deep-explore
  "NL query → nearest node → structural BFS with content.
   Composite: explore(limit=1) → focus(start_node=best_hit) → summarize(frontier).
   Single call replaces the 3-step dance LLMs must currently do.

   Params: query (required), max_depth (default 2), min_confidence (default 0.5),
           direction (default :both), scope"
  [{:keys [query max_depth min_confidence direction scope]}]
  (if (str/blank? query)
    (lookup/error-result "query is required")
    (let [;; Step 1: find nearest node via explore
          explore-result (explore-via-shape {:query query :scope scope :limit 1})
          explore-data   (some-> explore-result :text lookup/from-json)
          best-hit       (first (:results explore-data))]
      (if-not best-hit
        (lookup/text-result {:command "deep-explore"
                             :query query
                             :error "No matching nodes found"
                             :results []})
        (let [seed-id (:id best-hit)
              ;; Step 2: structural BFS from best hit (exclude co-accessed)
              focus-result (traverse/handle-focus {:start_node        seed-id
                                                   :direction         (or direction :both)
                                                   :max_depth         (or max_depth 2)
                                                   :min_confidence    (or min_confidence 0.5)
                                                   :exclude_relations ["co-accessed"]})
              focus-data   (some-> focus-result :text lookup/from-json)
              neighbor-ids (->> (:results focus-data)
                                (map :node-id)
                                (remove nil?)
                                vec)
              ;; Step 3: batch preview on frontier nodes
              summaries-result (when (seq neighbor-ids)
                                 (traverse/handle-summarize
                                  {:ids (vec (take 20 neighbor-ids))}))
              summaries-data   (some-> summaries-result :text lookup/from-json)
              summary-map      (into {} (map (fn [s] [(:id s) s])
                                             (:summaries summaries-data)))
              ;; Merge focus results with summaries
              neighborhood (mapv (fn [focus-node]
                                   (let [nid     (:node-id focus-node)
                                         preview (get summary-map nid)]
                                     (merge focus-node
                                            (when preview
                                              {:type    (:type preview)
                                               :tags    (:tags preview)
                                               :preview (:preview preview)}))))
                                 (:results focus-data))]
          (lookup/text-result {:command      "deep-explore"
                               :query        query
                               :seed         best-hit
                               :neighborhood neighborhood
                               :result-count (count neighborhood)}))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> path-edge-views
      [:=> [:cat [:sequential :any] [:sequential :map] ifn?] [:vector :map]])
;; When the core path handler's answer cannot be parsed it is returned verbatim
;; (whatever map the host handler produced), so relate promises a map, not McpText.
(m/=> handle-relate [:=> [:cat gs/RelateParams] :map])
(m/=> handle-deep-explore [:=> [:cat gs/DeepExploreParams] gs/McpText])
