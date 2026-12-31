;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate.traverse
  "Single-step BFS operations — outline / focus / expand / frontier / summarize.

   These are the low-level traversal primitives exposed to agents:
   each one walks the KG from a seed (or set of seeds) with quality
   gates, emits a structured text-result, and is idempotent."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [hive-knowledge.graph.edge-tiers :as et]
            [clojure.string :as str]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

;; =============================================================================
;; Default relation gate
;; =============================================================================

(defn- default-excluded-relations
  "Relations a walker skips unless the caller names its own `exclude_relations`.

   Derived from `edge-tiers` rather than hardcoded, so the statistical class has
   ONE definition. Today: #{:co-accessed :projects-to :relates}. focus already
   excluded :co-accessed but not :projects-to — the largest machine class in the
   KG — and outline/frontier had no gate at all."
  []
  (et/statistical-relations))

(defn- exclude-set
  "Caller-supplied exclusions win outright; otherwise the tier default."
  [exclude_relations]
  (if (seq exclude_relations)
    (set (map keyword exclude_relations))
    (default-excluded-relations)))

(defn neighbor-view
  "Project a traversed edge to its legacy route shape, adding predicate only
   when the edge carries one. Scope remains exclusive to expand/neighborhood."
  [edge current route depth]
  (cond-> (assoc (select-keys (lookup/edge->node-view edge current)
                              [:node-id :confidence :predicate])
                 :relation (:kg-edge/relation edge))
    (#{:outline :focus} route) (assoc :depth depth)
    (= :focus route) (assoc :from (:kg-edge/from edge))))

;; =============================================================================
;; 1. outline — graph skeleton, no content
;; =============================================================================

(defn handle-outline
  "BFS traversal returning only skeleton data (no content/tags).
   Much smaller payload than full traverse — ideal for initial exploration.

   Params: start_node, direction, max_depth, min_confidence, exclude_relations"
  [{:keys [start_node direction max_depth min_confidence exclude_relations]}]
  (if (str/blank? start_node)
    (lookup/error-result "start_node is required")
    (let [dir-kw      (or direction :outgoing)
          max-depth   (or max_depth 2)
          min-conf    (or min_confidence 0.0)
          exclude     (exclude-set exclude_relations)
          filter-opts {:min-confidence min-conf
                       :exclude-relations exclude}]
      (loop [queue [[start_node 0 [start_node]]]
             visited #{start_node}
             results []]
        (if (empty? queue)
          (lookup/text-result {:command "outline"
                               :start-node start_node
                               :result-count (count results)
                               :results results})
          (let [[current depth path] (first queue)
                rest-queue (rest queue)]
            (if (>= depth max-depth)
              (recur rest-queue visited results)
              (let [edges (lookup/filter-edges (lookup/adjacent-edges current dir-kw) filter-opts)
                    new-neighbors (->> edges
                                       (map #(vector (lookup/edge->neighbor % current) %))
                                       (remove #(contains? visited (first %))))
                    new-results (mapv (fn [[_ edge]]
                                        (neighbor-view edge current :outline (inc depth)))
                                      new-neighbors)
                    new-queue (mapv (fn [[nid _]] [nid (inc depth) (conj path nid)])
                                    new-neighbors)]
                (recur (into (vec rest-queue) new-queue)
                       (into visited (map first new-neighbors))
                       (into results new-results))))))))))

;; =============================================================================
;; 2. focus — BFS with quality gates, full filtered results
;; =============================================================================

(defn handle-focus
  "BFS with pruning DURING traversal — only returns quality-filtered nodes.
   Default: min_confidence=0.5, exclude co-accessed edges.

   Params: start_node, direction, max_depth, min_confidence, exclude_relations"
  [{:keys [start_node direction max_depth min_confidence exclude_relations]}]
  (if (str/blank? start_node)
    (lookup/error-result "start_node is required")
    (let [dir-kw      (or direction :outgoing)
          max-depth   (or max_depth 2)
          min-conf    (or min_confidence 0.5)
          exclude     (exclude-set exclude_relations)
          filter-opts {:min-confidence min-conf
                       :exclude-relations exclude}]
      (loop [queue [[start_node 0]]
             visited #{start_node}
             results []]
        (if (empty? queue)
          (lookup/text-result {:command "focus"
                               :start-node start_node
                               :min-confidence min-conf
                               :excluded-relations (mapv name exclude)
                               :result-count (count results)
                               :results results})
          (let [[current depth] (first queue)
                rest-queue (rest queue)]
            (if (>= depth max-depth)
              (recur rest-queue visited results)
              (let [edges (lookup/filter-edges (lookup/adjacent-edges current dir-kw) filter-opts)
                    new-neighbors (->> edges
                                       (map #(vector (lookup/edge->neighbor % current) %))
                                       (remove #(contains? visited (first %))))
                    new-results (mapv (fn [[_ edge]]
                                        (neighbor-view edge current :focus (inc depth)))
                                      new-neighbors)
                    new-queue (mapv (fn [[nid _]] [nid (inc depth)]) new-neighbors)]
                (recur (into (vec rest-queue) new-queue)
                       (into visited (map first new-neighbors))
                       (into results new-results))))))))))

;; =============================================================================
;; 3. expand — single node → grouped edge summary
;; =============================================================================

(defn handle-expand
  "Single node → edges grouped by relation type.
   Co-accessed relations are collapsed to {:count N :top-3 [ids]}.

   Params: node_id, direction"
  [{:keys [node_id direction]}]
  (if (str/blank? node_id)
    (lookup/error-result "node_id is required")
    (let [dir-kw  (or direction :both)
          edges   (lookup/adjacent-edges node_id dir-kw)
          grouped (group-by :kg-edge/relation edges)
          formatted
          (into {}
                (map (fn [[rel edges]]
                       (let [neighbors (mapv #(lookup/edge->neighbor % node_id) edges)]
                         [rel
                          (if (= rel :co-accessed)
                            ;; Collapse co-accessed to count + top-3
                            {:count (count edges)
                             :top-3 (vec (take 3 (sort-by
                                                  #(- (or (:kg-edge/confidence %) 0))
                                                  neighbors)))}
                            ;; Full detail for meaningful relations (predicate
                            ;; surfaces for open :relates edges via edge->node-view)
                            {:count (count edges)
                             :nodes (mapv #(lookup/edge->node-view % node_id) edges)})]))
                     grouped))]
      (lookup/text-result {:command "expand"
                           :node-id node_id
                           :direction (name dir-kw)
                           :total-edges (count edges)
                           :relations formatted}))))

;; =============================================================================
;; 4. frontier — grow tree one ring from seen set
;; =============================================================================

(defn handle-frontier
  "Given seen set + around node, return unexplored neighbors (depth=1).
   Enables iterative tree-growth: agent calls frontier repeatedly.

   An explicit `relations` allow-list wins outright (ask for :co-accessed and you
   get it); with none given, the statistical tier is excluded by default.

   Params: around, seen (array), min_confidence, relations"
  [{:keys [around seen min_confidence relations]}]
  (if (str/blank? around)
    (lookup/error-result "around is required")
    (let [seen-set    (set (or seen []))
          min-conf    (or min_confidence 0.0)
          rel-set     (when (seq relations) (set (map keyword relations)))
          filter-opts (cond-> {:min-confidence min-conf}
                        rel-set       (assoc :relations rel-set)
                        (not rel-set) (assoc :exclude-relations
                                             (default-excluded-relations)))
          edges       (lookup/filter-edges (lookup/adjacent-edges around :both) filter-opts)
          new-neighbors (->> edges
                             (map #(vector (lookup/edge->neighbor % around) %))
                             (remove #(contains? seen-set (first %)))
                             ;; Deduplicate by neighbor ID
                             (into {} (map (fn [[nid edge]] [nid edge]))))]
      (lookup/text-result {:command "frontier"
                           :around around
                           :seen-count (count seen-set)
                           :new-count (count new-neighbors)
                           :neighbors (mapv (fn [[_ edge]]
                                              (neighbor-view edge around :frontier nil))
                                            new-neighbors)}))))

;; =============================================================================
;; 5. summarize — batch preview for selected nodes
;; =============================================================================

(defn handle-summarize
  "Array of IDs → [{:id :type :tags :preview}] where preview = first 2 lines.
   Useful after outline/frontier to peek at selected nodes.

   Params: ids (array)"
  [{:keys [ids]}]
  (if (or (nil? ids) (empty? ids))
    (lookup/error-result "ids is required (array of node IDs)")
    (let [summaries
          (mapv (fn [id]
                  (if-let [entry (lookup/get-entry id)]
                    {:id id
                     :type (or (:type entry) "unknown")
                     :tags (vec (take 5 (or (:tags entry) [])))
                     :preview (let [content (or (:content entry) "")]
                                (->> (str/split-lines content)
                                     (remove str/blank?)
                                     (take 2)
                                     (str/join "\n")))}
                    {:id id :error "not found"}))
                ids)]
      (lookup/text-result {:command "summarize"
                           :count (count summaries)
                           :summaries summaries}))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> neighbor-view
      [:=> [:cat gs/Edge :any gs/Route [:maybe :int]]
       [:map
        [:node-id [:maybe :string]]
        [:confidence [:maybe number?]]
        [:relation [:maybe :keyword]]
        [:predicate {:optional true} :string]
        [:depth {:optional true} [:maybe :int]]
        [:from {:optional true} [:maybe :string]]]])
(m/=> handle-outline [:=> [:cat gs/WalkParams] gs/McpText])
(m/=> handle-focus [:=> [:cat gs/WalkParams] gs/McpText])
(m/=> handle-expand [:=> [:cat gs/ExpandParams] gs/McpText])
(m/=> handle-frontier [:=> [:cat gs/FrontierParams] gs/McpText])
(m/=> handle-summarize [:=> [:cat gs/SummarizeParams] gs/McpText])
