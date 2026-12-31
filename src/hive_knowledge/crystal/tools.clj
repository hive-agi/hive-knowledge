;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; This file contains crystal intelligence algorithms developed
;; for the Hive MCP system. 
;; See LICENSE.

(ns hive-knowledge.crystal.tools
  "Crystal edge building intelligence - auto-KG edge creation algorithms.

   Extension points for wrap session KG edge generation.
   Registry key: :ck/a (build-crystal-edges)"
  (:require [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-knowledge.crystal.lifecycle-schema :as ls]))

;; =============================================================================
;; Configuration Constants
;; =============================================================================

(def ^:private ^:const max-auto-kg-edges
  "Maximum total auto-KG edges per wrap session. Prevents edge explosion."
  50)

(def ^:private ^:const co-accessed-confidence
  "Confidence assigned to :co-accessed edges.
   Higher than system auto (0.3) to indicate verified co-access in session."
  0.6)

;; =============================================================================
;; Edge Creation Helpers
;; =============================================================================

(defn- resolve-add-edge!
  "Lazily resolve hive-mcp's add-edge! function. Returns fn or nil."
  []
  (rescue nil
    (requiring-resolve 'hive-mcp.knowledge-graph.edges/add-edge!)))

(defn- safe-add-edge!
  "Attempt to create a single :derived-from KG edge. Returns edge-id or nil."
  [summary-id source-id project-id agent-id]
  (rescue nil
    (when-let [add-edge! (resolve-add-edge!)]
          (add-edge! {:from summary-id
                      :to source-id
                      :relation :derived-from
                      :scope project-id
                      :created-by agent-id
                      :source-type :automated}))))

(defn- create-derived-from-edges!
  "Create :derived-from KG edges linking a summary to its source entries.

   Edges flow: summary-id -> source-id (summary was derived from sources)

   Returns {:created-count n :edge-ids [ids]} or nil when no sources."
  [summary-id source-ids project-id agent-id]
  (when (and summary-id (seq source-ids))
    (let [edge-ids (into [] (keep #(safe-add-edge! summary-id % project-id agent-id)) source-ids)]
      {:created-count (count edge-ids)
       :edge-ids edge-ids})))

(defn- safe-add-co-accessed-edge!
  "Attempt to create a single :co-accessed KG edge with confidence 0.6.
   Returns edge-id or nil on failure."
  [summary-id accessed-id project-id agent-id]
  (rescue nil
    (when-let [add-edge! (resolve-add-edge!)]
          (add-edge! {:from summary-id
                      :to accessed-id
                      :relation :co-accessed
                      :confidence co-accessed-confidence
                      :scope project-id
                      :created-by agent-id
                      :source-type :co-access}))))

(defn- create-co-accessed-edges!
  "Create :co-accessed KG edges linking a summary to accessed memory entries.

   Edges flow: summary-id -> accessed-id (summary co-accessed with source)
   Confidence: 0.6 (higher than system auto 0.3, per plan spec).

   Returns {:created-count n :edge-ids [ids]} or nil when no targets."
  [summary-id accessed-ids project-id agent-id]
  (when (and summary-id (seq accessed-ids))
    (let [edge-ids (into [] (keep #(safe-add-co-accessed-edge! summary-id % project-id agent-id)) accessed-ids)]
      {:created-count (count edge-ids)
       :edge-ids edge-ids})))

;; =============================================================================
;; ID Extraction from Harvested Data
;; =============================================================================

(defn- extract-created-ids
  "Extract IDs of memories created during this session.
   Includes progress-notes, completed-tasks, and tracked created IDs from step 2/4."
  [{:keys [progress-notes completed-tasks memory-ids-created]}]
  (->> (concat (keep :id progress-notes)
               (keep :id completed-tasks)
               (keep :id memory-ids-created))
       (filter some?)
       (distinct)
       (vec)))

(defn- extract-accessed-ids
  "Extract IDs of memories accessed during this session.
   Uses the :memory-ids-accessed key added by step 4 harvest-all enhancement."
  [{:keys [memory-ids-accessed]}]
  (->> (or memory-ids-accessed [])
       (filter some?)
       (distinct)
       (vec)))

;; =============================================================================
;; Main Edge Building Logic (:ck/a)
;; =============================================================================

(defn build-crystal-edges
  "Create auto-KG edges for a wrap session summary.

   Input: {:keys [summary-id harvested project-id agent-id]}
     - summary-id: ID of the wrap summary entry
     - harvested: harvested session data map
     - project-id: project scope for edges
     - agent-id: agent attribution for edges

   Output: {:derived-from result, :co-accessed result,
            :total-edges n, :capped? bool}

   Edge creation strategy:
   - Created IDs get :derived-from edges (summary derived from them)
   - Accessed IDs get :co-accessed edges (confidence 0.6)
   - Capped at 50 total edges (derived-from prioritized over co-accessed)

   Registry key: :ck/a"
  [{:keys [summary-id harvested project-id agent-id]}]
  (let [created-ids (extract-created-ids harvested)
        raw-accessed (extract-accessed-ids harvested)
        ;; Remove summary-id to avoid self-edges
        accessed-ids (filterv #(not= % summary-id) raw-accessed)
        ;; Remove created IDs from accessed (no duplicate edges)
        created-set (set created-ids)
        accessed-ids (filterv (complement created-set) accessed-ids)
        ;; Cap: 50 total, prioritize derived-from over co-accessed
        max-created (min (count created-ids) max-auto-kg-edges)
        remaining (max 0 (- max-auto-kg-edges max-created))
        max-accessed (min (count accessed-ids) remaining)
        capped-created (vec (take max-created created-ids))
        capped-accessed (vec (take max-accessed accessed-ids))
        total-requested (+ (count created-ids) (count accessed-ids))
        ;; Create edges
        derived-result (when (seq capped-created)
                         (create-derived-from-edges! summary-id capped-created project-id agent-id))
        co-accessed-result (when (seq capped-accessed)
                             (create-co-accessed-edges! summary-id capped-accessed project-id agent-id))]
    {:derived-from derived-result
     :co-accessed co-accessed-result
     :total-edges (+ (or (:created-count derived-result) 0)
                     (or (:created-count co-accessed-result) 0))
     :capped? (> total-requested max-auto-kg-edges)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> build-crystal-edges [:=> [:cat ls/CrystalEdgesIn] ls/CrystalEdges])

(comment
  ;; Example usage (single map arg — caller wraps positional args into map)
  (build-crystal-edges
   {:summary-id "summary-123"
    :harvested {:progress-notes [{:id "note-1"} {:id "note-2"}]
                :completed-tasks [{:id "task-1"}]
                ;; memory-ids-created is [{:id str :timestamp str}] from recall/flush-created-ids!
                :memory-ids-created [{:id "mem-1" :timestamp "2026-01-01"}
                                     {:id "mem-2" :timestamp "2026-01-02"}]
                :memory-ids-accessed ["mem-3" "mem-4" "mem-5" "summary-123"]}
    :project-id "hive-mcp"
    :agent-id "ling-worker"})
  ;; => {:derived-from {:created-count 5 :edge-ids [...]}
  ;;     :co-accessed {:created-count 3 :edge-ids [...]}
  ;;     :total-edges 8
  ;;     :capped? false}

  ;; With capping
  (build-crystal-edges
   {:summary-id "summary-456"
    :harvested {:memory-ids-created (mapv #(hash-map :id (str %) :timestamp "t") (range 60))
                :memory-ids-accessed (vec (range 100 150))}
    :project-id "hive-mcp"
    :agent-id "ling-worker"})
  ;; => {:derived-from {:created-count 50 :edge-ids [...]}
  ;;     :co-accessed nil
  ;;     :total-edges 50
  ;;     :capped? true}
  )
