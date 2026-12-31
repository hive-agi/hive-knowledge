;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.epic
  "Epic cascade activation — Phase 1 of Vulcan roadmap.
   When an epic task moves to 'doing', auto-cascade child tasks.

   Epic detection: tag-based — task has \"epic\" in its Chroma tags.
   Child discovery: KG edges — tasks with :depends-on or :derived-from
   edges pointing TO the epic (incoming edges).
   Cascade: only 'todo' children are moved to 'doing'.

   Returns CascadeOutcome ADT from cascade-to-doing!."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.kanban.domain :as domain]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; --- Infrastructure -----------------------------------------------------------

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :kanban/dependency-unavailable {:symbol sym})))

;; --- Domain Constants ---------------------------------------------------------

(def ^:private cascade-relations
  "KG relations that indicate parent-child task dependency."
  #{:depends-on :derived-from})

;; --- Epic Detection -----------------------------------------------------------

(defn epic-task?
  "Check if task-id is an epic (has \"epic\" tag in Chroma).
   Pure read, no side effects beyond Chroma lookup."
  [task-id]
  (r/rescue false
            (when-let [get-entry (:ok (resolve-api! 'hive-mcp.vectordb.facade/get-entry-by-id))]
              (let [entry (get-entry task-id)]
                (boolean
                 (some #(= "epic" (str %))
                       (:tags entry)))))))

;; --- Child Discovery ----------------------------------------------------------

(defn find-child-task-ids
  "Find child task IDs via incoming KG edges to epic-id.
   Children are nodes with :depends-on or :derived-from edges pointing TO the epic.
   Returns vector of child IDs."
  [epic-id]
  (r/rescue []
            (when-let [get-to (:ok (resolve-api! 'hive-mcp.knowledge-graph.edges/get-edges-to))]
              (let [incoming (get-to epic-id)]
                (->> incoming
                     (filter #(cascade-relations (:kg-edge/relation %)))
                     (mapv :kg-edge/from)
                     distinct
                     vec)))))

(defn find-movable-children
  "Batch-fetch child entries from Chroma, filter to 'todo' status only.
   Returns vector of {:id :title :status} for children that can be cascaded."
  [child-ids]
  (r/rescue []
            (when-let [get-entry (:ok (resolve-api! 'hive-mcp.vectordb.facade/get-entry-by-id))]
              (->> child-ids
                   (keep (fn [cid]
                           (r/rescue nil
                                     (when-let [entry (get-entry cid)]
                                       (let [content (:content entry)
                                             status  (or (get content :status)
                                                         (get content "status"))]
                                         (when (= "todo" status)
                                           {:id     cid
                                            :title  (or (get content :title)
                                                        (get content "title")
                                                        cid)
                                            :status status}))))))
                   vec))))

;; --- Cascade Orchestrator -----------------------------------------------------

(defn cascade-to-doing!
  "Orchestrate epic cascade: find children → filter movable → move each to 'doing'.
   Uses original-move-fn so children go through the same enrichment pipeline.
   Children won't have 'epic' tag, so no recursive cascade.

   Returns CascadeOutcome ADT."
  [epic-id directory original-move-fn]
  (r/rescue (domain/cascade-outcome :cascade/partial
                                    {:cascaded 0 :skipped 0 :errors 1})
            (let [child-ids (find-child-task-ids epic-id)
                  _         (log/info "epic-cascade: epic" epic-id "has" (count child-ids) "child task(s)")]
              (if (empty? child-ids)
                (domain/cascade-outcome :cascade/no-children)
                (let [movable   (find-movable-children child-ids)
                      skipped   (- (count child-ids) (count movable))
                      results   (doall
                                 (map (fn [{:keys [id title]}]
                                        (let [result (r/try-effect* :kanban/cascade-failed
                                                                    (log/info "epic-cascade: moving child" id (str "\"" title "\"") "to doing")
                                                                    (original-move-fn {:task_id    id
                                                                                       :new_status "doing"
                                                                                       :directory  directory}))]
                                          (if (r/ok? result)
                                            {:id id :status :cascaded}
                                            (do (log/warn "epic-cascade: failed to move child" id "-" (:message result))
                                                {:id id :status :error}))))
                                      movable))
                      cascaded  (count (filter #(= :cascaded (:status %)) results))
                      errors    (count (filter #(= :error (:status %)) results))]
                  (log/info "epic-cascade: done. cascaded=" cascaded "skipped=" skipped "errors=" errors)
                  (if (zero? errors)
                    (domain/cascade-outcome :cascade/success {:cascaded cascaded :skipped skipped})
                    (domain/cascade-outcome :cascade/partial {:cascaded cascaded :skipped skipped :errors errors})))))))

;; nil when the host facade is not resolvable (the when-let falls through).
(m/=> epic-task? [:=> [:cat :any] [:maybe :boolean]])

(m/=> find-child-task-ids [:=> [:cat :any] [:maybe [:vector :any]]])

(m/=> find-movable-children
      [:=> [:cat [:maybe [:sequential :any]]]
       [:maybe [:vector [:map [:id :any] [:title :any] [:status [:= "todo"]]]]]])

(m/=> cascade-to-doing!
      [:=> [:cat :any :any ifn?] domain/CascadeOutcomeMalli])
