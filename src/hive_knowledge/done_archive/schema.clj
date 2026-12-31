(ns hive-knowledge.done-archive.schema
  "Schema definitions for the done archive.

   Three entity types:
   - done-task:  Completed kanban tasks (durable, append-mostly)
   - task-edge:  Graph relationships between done tasks
   - milestone:  Named groupings with progress tracking

   DataScript-style schema format, used directly by Datahike with
   :schema-flexibility :read. Datahike enables immutable history
   for time-travel queries (as-of, since, history)."
  (:require [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

;; =============================================================================
;; Done Task Entity
;; =============================================================================

(def done-task-schema
  "Schema for completed kanban tasks archived to durable storage."
  {:done-task/id           {:db/unique :db.unique/identity
                            :db/doc "Unique task ID (from kanban, UUID string)"}
   :done-task/title        {:db/doc "Task title/description"}
   :done-task/scope        {:db/doc "Project scope (project-id string)"}
   :done-task/agent-id     {:db/doc "Agent that completed the task"}
   :done-task/completed-at {:db/doc "Completion timestamp (inst)"}
   :done-task/archived-at  {:db/doc "Archive timestamp (inst)"}
   :done-task/files        {:db/cardinality :db.cardinality/many
                            :db/doc "Set of file paths touched by this task"}
   :done-task/tags         {:db/cardinality :db.cardinality/many
                            :db/doc "Set of classification tags"}
   :done-task/session-id   {:db/doc "Session ID when task was completed"}
   :done-task/duration-ms  {:db/doc "Estimated task duration in milliseconds"}
   :done-task/context      {:db/doc "Optional context/notes string"}
   :done-task/created-at   {:db/doc "Kanban task creation timestamp (inst)"}
   :done-task/started-at   {:db/doc "Kanban task start timestamp (inst)"}
   :done-task/description  {:db/doc "Task description at completion"}
   :done-task/priority     {:db/doc "Task priority at completion"}})

;; =============================================================================
;; Task Edge Entity (Graph Links)
;; =============================================================================

(def task-edge-relations
  "Valid relation types for task graph edges.

   - :depends-on    - Task required another to be done first
   - :derived-from  - Task was spawned/inspired by another
   - :supersedes    - Task replaces a previous task
   - :refines       - Task improves on a previous task"
  #{:depends-on :derived-from :supersedes :refines})

(def task-edge-schema
  "Schema for directed edges between done tasks."
  {:task-edge/id         {:db/unique :db.unique/identity
                          :db/doc "Unique edge ID (UUID string)"}
   :task-edge/from       {:db/doc "Source done-task ID"}
   :task-edge/to         {:db/doc "Target done-task ID"}
   :task-edge/relation   {:db/doc "Relation keyword from task-edge-relations"}
   :task-edge/created-at {:db/doc "Edge creation timestamp (inst)"}
   :task-edge/created-by {:db/doc "Agent/system that created this edge"}
   :task-edge/confidence {:db/doc "Confidence score 0.0-1.0"}})

;; =============================================================================
;; Milestone Entity
;; =============================================================================

(def milestone-statuses
  "Valid milestone status values.

   - :open       - Active, accepting tasks
   - :completed  - All tasks done, milestone achieved
   - :abandoned  - Milestone dropped/cancelled"
  #{:open :completed :abandoned})

(def milestone-schema
  "Schema for milestone groupings with progress tracking."
  {:milestone/id          {:db/unique :db.unique/identity
                           :db/doc "Unique milestone ID (UUID string)"}
   :milestone/name        {:db/doc "Human-readable milestone name"}
   :milestone/scope       {:db/doc "Project scope (project-id string)"}
   :milestone/description {:db/doc "Milestone description"}
   :milestone/target-date {:db/doc "Target completion date (inst, optional)"}
   :milestone/created-at  {:db/doc "Creation timestamp (inst)"}
   :milestone/status      {:db/doc "Status keyword from milestone-statuses"}
   :milestone/task-ids    {:db/cardinality :db.cardinality/many
                           :db/doc "Set of done-task IDs belonging to this milestone"}})

;; =============================================================================
;; Schema Access
;; =============================================================================

(defn full-schema
  "Returns the combined done-archive schema (tasks + edges + milestones).
   DataScript-style format — works with Datahike :schema-flexibility :read."
  []
  (merge done-task-schema task-edge-schema milestone-schema))

(def AttrSchema
  "A DataScript-style schema: attribute keyword -> its property map."
  [:map-of :keyword [:map [:db/doc {:optional true} :string]]])

(m/=> full-schema [:=> [:cat] AttrSchema])

(defn datahike-schema
  "Get the Datahike-compatible done-archive schema.
   With :schema-flexibility :read, Datahike accepts DataScript-style schema
   directly — no value-type translation needed (unlike Datalevin)."
  []
  (full-schema))

(m/=> datahike-schema [:=> [:cat] AttrSchema])

;; =============================================================================
;; Validation
;; =============================================================================

(defn valid-task-edge-relation?
  "Check if a relation type is valid for task edges."
  [relation]
  (contains? task-edge-relations relation))

(m/=> valid-task-edge-relation? [:=> [:cat :any] :boolean])

(defn valid-milestone-status?
  "Check if a milestone status is valid."
  [status]
  (contains? milestone-statuses status))

(m/=> valid-milestone-status? [:=> [:cat :any] :boolean])

(defn valid-confidence?
  "Check if confidence score is in valid range [0.0, 1.0]."
  [confidence]
  (and (number? confidence)
       (<= 0.0 confidence 1.0)))

(m/=> valid-confidence? [:=> [:cat :any] :boolean])
