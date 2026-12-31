(ns hive-knowledge.kanban.read
  "Read one kanban task through the hive-spi kanban read port
   (hive-spi.kanban.registry/get-task), which the host's CoreKanban provider
   serves from hive-mcp.vectordb.kanban-facade.

   `task-entry` answers the task in the store-entry shape the kanban
   namespaces here read ({:id :tags :content {:title :status ...}}). With no
   IKanbanRead provider registered the port answers nil for every id; that is
   counted (hive-knowledge.host.degrade, seam :kanban/read-port) so a board
   nobody serves does not pass for a task that does not exist."
  (:require [hive-spi.kanban.registry :as registry]
            [hive-knowledge.host.degrade :as degrade]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(defn task
  "The port's Task for `id`, or nil. A read with no provider is counted."
  [id]
  (when (string? id)
    (if (registry/registered? :IKanbanRead)
      (try (registry/get-task id)
           (catch Exception e
             (degrade/record! :kanban/read-failed {:id id :message (ex-message e)})
             nil))
      (do (degrade/record! :kanban/read-port {:id id}) nil))))

(defn task->entry
  "A port Task in the store-entry shape: :id and :tags on top, the rest
   under :content."
  [t]
  (when t
    {:id      (:id t)
     :tags    (vec (:tags t))
     :content (dissoc t :id :tags)}))

(defn task-entry
  "The task `id` in store-entry shape, or nil."
  [id]
  (task->entry (task id)))

(def ^:private Entry
  [:map [:id :string] [:tags [:vector :string]] [:content :map]])

(m/=> task [:=> [:cat :any] [:maybe :map]])
(m/=> task->entry [:=> [:cat [:maybe :map]] [:maybe Entry]])
(m/=> task-entry [:=> [:cat :any] [:maybe Entry]])
