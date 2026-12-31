;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.core
  "Facade: collect rows through the Sources ports, fold, aggregate."
  (:require [hive-knowledge.task-timeline.evolution :as evolution]
            [hive-knowledge.task-timeline.fold :as fold]
            [hive-knowledge.task-timeline.ports :as ports]
            [hive-knowledge.task-timeline.schema :as s]
            [malli.core :as m]))

;; --- collect -----------------------------------------------------------------

(defn- read-port [provider f arg]
  (if provider (vec (f provider arg)) []))

(defn- task-sources
  "Rows already read -> one TaskSources per id, in `ids` order."
  [ids entries mutations archived]
  (let [entry-by    (into {} (map (juxt :id identity)) entries)
        muts-by     (group-by :task-id mutations)
        archived-by (into {} (map (juxt :task-id identity)) archived)]
    (mapv (fn [id] {:entry     (entry-by id)
                    :mutations (muts-by id)
                    :archive   (archived-by id)})
          ids)))

(defn- collect
  [{:keys [kanban mutations archive]} ids entries]
  (task-sources ids
                (or entries (read-port kanban ports/entries-by-id ids))
                (read-port mutations ports/mutations-for ids)
                (read-port archive ports/archived-for ids)))

;; --- facade ------------------------------------------------------------------

(defn timelines
  "Sources + task ids -> Timelines; ids no source knows are dropped."
  ([sources task-ids] (timelines sources task-ids {}))
  ([sources task-ids opts]
   (let [ids (vec (distinct task-ids))]
     (into [] (keep #(fold/fold-timeline % opts)) (collect sources ids nil)))))

(defn timeline
  "Sources + task id -> Timeline, or nil."
  ([sources task-id] (timeline sources task-id {}))
  ([sources task-id opts] (first (timelines sources [task-id] opts))))

(defn evolution
  "Sources + EvolutionQuery -> Evolution. The kanban port picks the candidate tasks."
  ([sources query] (evolution sources query {}))
  ([sources query opts]
   (let [entries (read-port (:kanban sources) ports/entries-in-scope query)
         ids     (vec (distinct (map :id entries)))]
     (evolution/aggregate
      (into [] (keep #(fold/fold-timeline % opts)) (collect sources ids entries))
      query))))

(m/=> timelines [:function
                 [:=> [:cat ports/Sources ports/TaskIds] [:vector s/Timeline]]
                 [:=> [:cat ports/Sources ports/TaskIds :map] [:vector s/Timeline]]])
(m/=> timeline [:function
                [:=> [:cat ports/Sources s/NonBlank] [:maybe s/Timeline]]
                [:=> [:cat ports/Sources s/NonBlank :map] [:maybe s/Timeline]]])
(m/=> evolution [:function
                 [:=> [:cat ports/Sources s/EvolutionQuery] s/Evolution]
                 [:=> [:cat ports/Sources s/EvolutionQuery :map] s/Evolution]])
