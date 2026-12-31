;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; This file contains crystal intelligence algorithms developed
;; for the Hive MCP system. 
;; See LICENSE.

(ns hive-knowledge.crystal.recall
  "Crystal recall intelligence - context detection and classification algorithms.

   Extension points for recall tracking with context-aware weighting.
   Registry keys: :cl/a (detect), :cl/b (classify), :cl/c (aggregate), :cl/d (merge)"
  (:require [malli.core :as m]
            [hive-knowledge.crystal.schema :as s]))

;; =============================================================================
;; Recall Context Detection (:cl/a)
;; =============================================================================

(defn detect-recall-context
  "Detect the context type of a recall event.

   Input: {:keys [source session project entry-session entry-project explicit?]}
   Output: keyword context type

   Context types:
   - :user-feedback - User explicitly marked as helpful
   - :explicit-reference - LLM explicitly cited this entry
   - :cross-project - Access crosses project boundaries
   - :cross-session - Access crosses session boundaries
   - :catchup-structural - Structural catchup query
   - :wrap-structural - Structural wrap query

   Registry key: :cl/a"
  [{:keys [source session project entry-session entry-project explicit?]}]
  (cond
    ;; User explicitly marked as helpful
    (= source "feedback")
    :user-feedback

    ;; LLM explicitly cited this entry
    explicit?
    :explicit-reference

    ;; Cross-project access
    (and project entry-project
         (not= project entry-project))
    :cross-project

    ;; Cross-session access
    (and session entry-session
         (not= session entry-session))
    :cross-session

    ;; Structural catchup query
    (= source "catchup")
    :catchup-structural

    ;; Structural wrap query
    (= source "wrap")
    :wrap-structural

    ;; Default: treat as explicit reference
    :else
    :explicit-reference))

;; =============================================================================
;; Query Intent Classification (:cl/b)
;; =============================================================================

(defn classify-query-intent
  "Classify a memory query to determine recall context.

   Input: [query-type tags caller]
   Output: keyword context type

   Distinguishes between structural queries (catchup/wrap scaffolding) and
   meaningful knowledge references.

   Registry key: :cl/b"
  [query-type tags caller]
  (cond
    ;; Catchup workflow queries
    (and (= caller "catchup")
         (or (some #{"session-summary"} tags)
             (some #{"session-notes"} tags)))
    :catchup-structural

    ;; Wrap workflow queries
    (and (= caller "wrap")
         (or (some #{"session-progress"} tags)
             (some #{"ephemeral"} tags)))
    :wrap-structural

    ;; Workflow queries for conventions/decisions are still meaningful
    (and (contains? #{"decision" "convention"} query-type)
         (contains? #{"catchup" "wrap"} caller))
    :explicit-reference

    ;; Everything else is meaningful
    :else
    :explicit-reference))

;; =============================================================================
;; Recall Aggregation (:cl/c)
;; =============================================================================

(defn aggregate-recalls
  "Aggregate recall events by context type.

   Input: vector of recall events [{:context ctx :timestamp ts ...} ...]
   Output: vector of {:context ctx :count n} sorted by count descending

   Groups recalls by context type and counts occurrences.

   Registry key: :cl/c"
  [recalls]
  (->> recalls
       (group-by :context)
       (map (fn [[ctx events]]
              {:context ctx
               :count (count events)}))
       (sort-by :count >)))

;; =============================================================================
;; Recall History Merging (:cl/d)
;; =============================================================================

(defn merge-recall-histories
  "Merge new recalls with existing recall history.

   Input: [existing new-recalls]
     - existing: vector of {:context ctx :count n}
     - new-recalls: vector of {:context ctx :timestamp ts ...}
   Output: vector of {:context ctx :count n} sorted by count descending

   Aggregates new recalls and merges counts with existing history.

   Registry key: :cl/d"
  [existing new-recalls]
  (let [new-aggregated (aggregate-recalls new-recalls)
        ;; Convert existing to map for merging
        existing-map (into {} (map (juxt :context :count) existing))
        new-map (into {} (map (juxt :context :count) new-aggregated))]
    ;; Merge counts
    (->> (merge-with + existing-map new-map)
         (map (fn [[ctx cnt]] {:context ctx :count cnt}))
         (sort-by :count >)
         (vec))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> detect-recall-context
      [:=> [:cat [:map
                  [:source {:optional true} [:maybe :string]]
                  [:session {:optional true} [:maybe :string]]
                  [:project {:optional true} [:maybe :string]]
                  [:entry-session {:optional true} [:maybe :string]]
                  [:entry-project {:optional true} [:maybe :string]]
                  [:explicit? {:optional true} [:maybe :boolean]]]]
       s/DetectedContext])

(m/=> classify-query-intent
      [:=> [:cat [:maybe :string] s/StringColl [:maybe :string]]
       s/QueryIntent])

(m/=> aggregate-recalls
      [:=> [:cat [:maybe [:sequential s/RecallEvent]]] [:sequential s/CountedRecall]])

(m/=> merge-recall-histories
      [:=> [:cat [:maybe [:sequential s/CountedRecall]] [:maybe [:sequential s/RecallEvent]]]
       [:vector s/CountedRecall]])

(comment
  ;; Example usage
  (detect-recall-context
   {:source "agent"
    :session "2026-01-04"
    :project "hive-mcp"
    :entry-session "2026-01-03"
    :entry-project "hive-mcp"
    :explicit? false})
  ;; => :cross-session

  (classify-query-intent "note" ["session-summary"] "catchup")
  ;; => :catchup-structural

  (aggregate-recalls
   [{:context :explicit-reference}
    {:context :explicit-reference}
    {:context :cross-session}
    {:context :catchup-structural}
    {:context :catchup-structural}
    {:context :catchup-structural}])
  ;; => [{:context :catchup-structural :count 3}
  ;;     {:context :explicit-reference :count 2}
  ;;     {:context :cross-session :count 1}]

  (merge-recall-histories
   [{:context :explicit-reference :count 5}
    {:context :cross-session :count 2}]
   [{:context :explicit-reference}
    {:context :catchup-structural}
    {:context :catchup-structural}])
  ;; => [{:context :explicit-reference :count 6}
  ;;     {:context :catchup-structural :count 2}
  ;;     {:context :cross-session :count 2}]
  )
