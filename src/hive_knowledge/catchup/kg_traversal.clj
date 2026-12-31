;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.catchup.kg-traversal
  "Pure KG traversal functions for catchup enrichment.

   Responsibility: Query the Knowledge Graph for related entries.
   All functions are pure modulo KG read queries (no mutations, no side effects).

   Extracted from catchup.enrichment (SRP split)."
  (:require [hive-knowledge.catchup.resolve :as resolve]
            [hive-weave.parallel :as wp]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

;; =============================================================================
;; KG Relation Extraction (pure)
;; =============================================================================

(def ^:const max-relations-per-type
  "Cap on ids retained per KG relation type in a per-entry :kg map (bounds ---CONTEXT--- size)."
  8)

(defn extract-kg-relations
  "Extract KG relationships from node context map.
   Pure function: context map in, relation map out.
   Each relation list is capped at `max-relations-per-type`."
  [{:keys [incoming outgoing]}]
  (let [extract-by-rel (fn [edges rel from?]
                         (->> (:edges edges)
                              (filter #(= (:kg-edge/relation %) rel))
                              (map #(if from?
                                      (:kg-edge/from %)
                                      (:kg-edge/to %)))
                              (take max-relations-per-type)
                              (vec)))
        supersedes (extract-by-rel outgoing :supersedes false)
        depends-on (extract-by-rel outgoing :depends-on false)
        derived-from (extract-by-rel outgoing :derived-from false)
        superseded-by (extract-by-rel incoming :supersedes true)
        depended-by (extract-by-rel incoming :depends-on true)
        contradicts-out (extract-by-rel outgoing :contradicts false)
        contradicts-in (extract-by-rel incoming :contradicts true)
        contradicts (vec (take max-relations-per-type (distinct (concat contradicts-out contradicts-in))))]
    (cond-> {}
      (seq supersedes) (assoc :supersedes supersedes)
      (seq superseded-by) (assoc :superseded-by superseded-by)
      (seq depends-on) (assoc :depends-on depends-on)
      (seq depended-by) (assoc :depended-by depended-by)
      (seq derived-from) (assoc :derived-from derived-from)
      (seq contradicts) (assoc :contradicts contradicts))))

;; =============================================================================
;; Batch KG Traversal
;; =============================================================================

(defn- traverse-ids
  "Traverse KG from multiple seed IDs with given opts.
   Returns flattened, deduplicated node-id vector.
   Common pattern extracted from find-related-via-* fns."
  [ids traverse-opts & [{:keys [exclude-ids]}]]
  (when (seq ids)
    (try
      (let [traverse (resolve/resolve! 'hive-mcp.knowledge-graph.queries/traverse)
            excluded (set (or exclude-ids []))]
        (->> ids
             (wp/bounded-pmap
              {:concurrency 4 :timeout-ms 10000}
              (fn [id]
                (rescue []
                  (mapv :node-id (traverse id traverse-opts)))))
             (remove nil?)
             (apply concat)
             (distinct)
             (remove excluded)
             (vec)))
      (catch Exception e
        (log/debug "KG traversal failed:" (.getMessage e))
        []))))

(defn find-related-via-session-summaries
  "Find entries related to session summaries via :derived-from traversal."
  [session-ids project-id]
  (traverse-ids session-ids
                {:direction :outgoing
                 :relations #{:derived-from}
                 :max-depth 2
                 :scope project-id}))

(defn find-related-decisions-via-kg
  "Find decisions connected via KG relationships.
   Excludes the seed decision IDs from results."
  [decision-ids project-id]
  (traverse-ids decision-ids
                {:direction :both
                 :relations #{:implements :refines :depends-on}
                 :max-depth 2
                 :scope project-id}
                {:exclude-ids decision-ids}))

;; =============================================================================
;; Entry-Level KG Enrichment
;; =============================================================================

(defn enrich-entry-with-kg
  "Enrich a single entry with its KG relationships."
  [entry]
  (try
    (when-let [entry-id (:id entry)]
      (let [get-node-context (resolve/resolve! 'hive-mcp.knowledge-graph.queries/get-node-context)
            context (get-node-context entry-id)
            relations (extract-kg-relations context)]
        (if (seq relations)
          (assoc entry :kg relations)
          entry)))
    (catch Exception e
      (log/debug "KG enrichment failed for" (:id entry) ":" (.getMessage e))
      entry)))

(defn enrich-entries-with-kg
  "Enrich a collection of entries with KG context (batch).
   Returns {:entries [...] :kg-count N}."
  [entries]
  (try
    (let [batch-get-node-contexts (resolve/resolve! 'hive-mcp.knowledge-graph.queries/batch-get-node-contexts)
          entry-ids (keep :id entries)
          contexts-map (batch-get-node-contexts entry-ids)
          enriched (mapv (fn [entry]
                           (if-let [entry-id (:id entry)]
                             (if-let [context (get contexts-map entry-id)]
                               (let [relations (extract-kg-relations context)]
                                 (if (seq relations)
                                   (assoc entry :kg relations)
                                   entry))
                               entry)
                             entry))
                         entries)
          kg-count (count (filter :kg enriched))]
      (when (pos? kg-count)
        (log/debug "Enriched" kg-count "entries with KG context (batch)"))
      {:entries enriched
       :kg-count kg-count})
    (catch Exception e
      (log/warn "KG enrichment failed:" (.getMessage e))
      {:entries entries
       :kg-count 0
       :warnings [(.getMessage e)]})))

;; =============================================================================
;; Co-Access Suggestions
;; =============================================================================

(defn find-co-accessed-suggestions
  "Find memory entries frequently co-accessed with the given entries."
  [entry-ids exclude-ids]
  (when (seq entry-ids)
    (try
      (let [batch-get-co-accessed (resolve/resolve! 'hive-mcp.knowledge-graph.edges/batch-get-co-accessed)
            excluded (set exclude-ids)
            co-accessed-map (batch-get-co-accessed entry-ids)
            co-accessed (->> (vals co-accessed-map)
                             (apply concat)
                             (remove #(contains? excluded (:entry-id %)))
                             (group-by :entry-id)
                             (map (fn [[eid entries]]
                                    {:entry-id eid
                                     :confidence (apply max (map :confidence entries))
                                     :co-access-count (count entries)}))
                             (sort-by (fn [{:keys [confidence co-access-count]}]
                                        (* confidence co-access-count))
                                      >)
                             (take 5)
                             vec)]
        (when (seq co-accessed)
          (log/debug "Found" (count co-accessed) "co-accessed suggestions"))
        co-accessed)
      (catch Exception e
        (log/debug "Co-access suggestions failed:" (.getMessage e))
        []))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private NodeId [:any {:gen/schema [:enum "n1" "n2" "n3"]}])

(def ^:private Edges
  [:maybe [:map [:edges {:optional true}
                 [:maybe [:sequential {:gen/max 4}
                          [:map
                           [:kg-edge/relation {:optional true}
                            [:any {:gen/schema [:enum :supersedes :depends-on :derived-from :contradicts :implements]}]]
                           [:kg-edge/from {:optional true} NodeId]
                           [:kg-edge/to {:optional true} NodeId]]]]]]])

(def NodeContext
  "A KG node context: incoming and outgoing edge lists."
  [:maybe [:map [:incoming {:optional true} Edges] [:outgoing {:optional true} Edges]]])

(def Relations
  "Per-relation id lists, each capped at `max-relations-per-type`; only
   non-empty relations appear."
  [:map-of [:enum :supersedes :superseded-by :depends-on :depended-by :derived-from :contradicts]
   [:vector {:min 1 :max max-relations-per-type} :any]])

(def ^:private Entry [:map [:id {:optional true} [:maybe :string]]])

(m/=> extract-kg-relations [:=> [:cat NodeContext] Relations])
(m/=> find-related-via-session-summaries
      [:=> [:cat [:maybe [:sequential :string]] [:maybe :string]] [:maybe [:vector :any]]])
(m/=> find-related-decisions-via-kg
      [:=> [:cat [:maybe [:sequential :string]] [:maybe :string]] [:maybe [:vector :any]]])
(m/=> enrich-entry-with-kg [:=> [:cat Entry] [:maybe Entry]])
(m/=> enrich-entries-with-kg
      [:=> [:cat [:sequential Entry]]
       [:map [:entries [:sequential Entry]] [:kg-count nat-int?]
        [:warnings {:optional true} [:vector [:maybe :string]]]]])
(m/=> find-co-accessed-suggestions
      [:=> [:cat [:maybe [:sequential :any]] [:maybe [:sequential :any]]]
       [:maybe [:vector [:map [:entry-id :any] [:confidence number?] [:co-access-count pos-int?]]]]])
