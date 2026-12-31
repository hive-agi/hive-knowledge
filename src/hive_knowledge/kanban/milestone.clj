;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.milestone
  "Milestone progress tracking and dependency boundary enforcement.

   Milestones are tasks tagged with 'milestone' in Chroma.
   Child tasks link via :depends-on or :derived-from KG edges (same as epics).

   Key functions:
   - milestone-progress: done children / total → {:percent, :status}
   - milestone-boundary-filter: exclude tasks from dependent milestones
   - check-milestone-completion!: emit hivemind shout on 100%"
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.epic :as epic]
            [hive-knowledge.kanban.read :as kanban-read]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Infrastructure
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :milestone/dependency-unavailable {:symbol sym})))

;; =============================================================================
;; Constants
;; =============================================================================

(def ^:private milestone-relations
  "KG relations indicating milestone-to-task dependency."
  #{:depends-on :derived-from})

(def ^:private milestone-dependency-relation
  "KG relation between milestones (M2 depends-on M1)."
  :depends-on)

;; =============================================================================
;; Core: Milestone Progress
;; =============================================================================

(defn- fetch-task-status
  "Task status read through the kanban port. Returns status string or nil."
  [task-id]
  (r/rescue nil (:status (kanban-read/task task-id))))

(defn milestone-progress
  "Calculate milestone completion progress.

   Input:  milestone-id (string)
   Output: {:milestone-id str, :title str, :total int, :done int,
            :percent float, :status :incomplete|:complete|:no-children}"
  [milestone-id]
  (r/rescue {:milestone-id milestone-id :total 0 :done 0 :percent 0.0
             :status :error}
            (let [;; Reuse epic's child discovery (same KG edge pattern)
                  child-ids (epic/find-child-task-ids milestone-id)]
              (if (empty? child-ids)
                {:milestone-id milestone-id :total 0 :done 0
                 :percent 0.0 :status :no-children}
                (let [statuses  (into {} (map (fn [cid] [cid (fetch-task-status cid)]) child-ids))
                      total     (count child-ids)
                      done      (count (filter #(= "done" (val %)) statuses))
                      percent   (if (pos? total) (* 100.0 (/ (double done) (double total))) 0.0)
              ;; Fetch milestone title from Chroma
                      title     (r/rescue milestone-id
                                          (or (:title (kanban-read/task milestone-id))
                                              milestone-id))]
                  {:milestone-id milestone-id
                   :title        title
                   :total        total
                   :done         done
                   :percent      percent
                   :status       (if (= done total) :complete :incomplete)})))))

;; =============================================================================
;; Milestone Boundary Filter
;; =============================================================================

(defn- find-milestone-dependencies
  "Find milestones that this milestone depends on.
   Returns vector of prerequisite milestone IDs."
  [milestone-id]
  (r/rescue []
            (when-let [get-from (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-from))]
              (let [outgoing (get-from milestone-id)]
                (->> outgoing
                     (filter #(= milestone-dependency-relation (:kg-edge/relation %)))
                     (mapv :kg-edge/to))))))

(defn has-milestone-tag?
  "Predicate: does the entry have a 'milestone' tag?"
  [entry]
  (boolean (some #(= "milestone" (str %)) (:tags entry []))))

(defn- find-all-milestones
  "Find all milestone task IDs from Chroma.
   Returns vector of milestone IDs."
  []
  (r/rescue []
    ;; Use search to find milestone-tagged entries
            (when-let [search-fn (:ok (resolve-api! 'hive-mcp.tools.memory.search/handle-search-semantic))]
              (let [result  (search-fn {:query "milestone" :limit 50 :exclude_tags []})
                    text    (when (map? result) (:text result))
                    parsed  (when (string? text)
                              (r/guard Exception nil
                                       ((requiring-resolve 'clojure.data.json/read-str) text :key-fn keyword)))
                    entries (cond
                              (sequential? parsed)            parsed
                              (sequential? (:results parsed)) (:results parsed)
                              :else [])]
                (->> entries
                     (filter has-milestone-tag?)
                     (mapv :id))))))

(defn milestone-boundary-filter
  "Post-filter for survey: exclude tasks belonging to milestones whose
   prerequisite milestones are incomplete.

   Input:  tasks (vector of task maps)
   Output: {:tasks [filtered], :excluded-count int, :reason str}"
  [tasks]
  (r/rescue {:tasks tasks :excluded-count 0 :reason "filter-error-passthrough"}
            (let [milestones   (find-all-milestones)
          ;; Build dependency map: {milestone-id → [prerequisite-ids]}
                  deps         (into {} (map (fn [mid] [mid (find-milestone-dependencies mid)])) milestones)
          ;; Find incomplete milestones
                  progress-map (into {} (map (fn [mid] [mid (milestone-progress mid)])) milestones)
                  incomplete   (set (keep (fn [[mid prog]]
                                            (when (= :incomplete (:status prog)) mid))
                                          progress-map))
          ;; Find milestones blocked by incomplete prerequisites
                  blocked-milestones (set (keep (fn [[mid prereqs]]
                                                  (when (some incomplete prereqs)
                                                    mid))
                                                deps))
          ;; Find child task IDs of blocked milestones
                  blocked-task-ids (into #{}
                                         (mapcat epic/find-child-task-ids)
                                         blocked-milestones)
          ;; Filter tasks
                  filtered (vec (remove #(blocked-task-ids (:id %)) tasks))
                  excluded (- (count tasks) (count filtered))]
              (when (pos? excluded)
                (log/info "milestone-boundary: excluded" excluded "tasks from blocked milestones"
                          (str/join ", " blocked-milestones)))
              {:tasks          filtered
               :excluded-count excluded
               :reason         (when (pos? excluded)
                                 (str "Excluded tasks from milestones blocked by: "
                                      (str/join ", " blocked-milestones)))})))

;; =============================================================================
;; Milestone Completion Events
;; =============================================================================

(defn- find-parent-milestone
  "Find the parent milestone of a task via KG edges.
   Returns milestone-id or nil."
  [task-id]
  (r/rescue nil
            (when-let [get-from (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-from))]
              (let [outgoing (get-from task-id)]
                (->> outgoing
                     (filter #(milestone-relations (:kg-edge/relation %)))
                     (map :kg-edge/to)
                     (some (fn [target-id]
                             (r/rescue nil
                                       (when-let [t (kanban-read/task target-id)]
                                         (when (has-milestone-tag? t)
                                           target-id))))))))))

(defn check-milestone-completion!
  "After a task moves to done, check if parent milestone is 100% complete.
   If complete, emit hivemind shout :completed.

   Called from lifecycle.clj after task → done."
  [task-id]
  (r/rescue nil
            (when-let [milestone-id (find-parent-milestone task-id)]
              (let [progress (milestone-progress milestone-id)]
                (when (= :complete (:status progress))
                  (log/info "MILESTONE COMPLETE:" (:title progress)
                            "(" (:done progress) "/" (:total progress) ")")
          ;; Emit hivemind shout
                  (r/rescue nil
                            (when-let [shout-fn (:ok (resolve-api! 'hive-mcp.hivemind.core/shout!))]
                              (shout-fn {:event_type "completed"
                                         :task       (str "Milestone: " (:title progress))
                                         :message    (str "Milestone '" (:title progress)
                                                          "' completed! (" (:done progress)
                                                          "/" (:total progress) " tasks done)")
                                         :data       {:milestone-id (:milestone-id progress)
                                                      :total        (:total progress)
                                                      :done         (:done progress)}})))
                  progress)))))

(m/=> milestone-progress [:=> [:cat :any] ks/MilestoneProgress])

(m/=> has-milestone-tag? [:=> [:cat [:maybe :map]] :boolean])

(m/=> milestone-boundary-filter
      [:=> [:cat [:maybe [:sequential :any]]] ks/BoundaryFilter])

(m/=> check-milestone-completion! [:=> [:cat :any] [:maybe ks/MilestoneProgress]])
