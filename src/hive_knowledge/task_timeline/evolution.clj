;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.evolution
  "Pure scope + month-window aggregate over Timelines."
  (:require [hive-knowledge.task-timeline.schema :as s]
            [hive-knowledge.task-timeline.time :as t]
            [malli.core :as m]))

(def ^:private zero {:created 0 :started 0 :done 0})

(defn in-scope?
  [scope timeline]
  (let [task-scope (get-in timeline [:task :scope])]
    (if (set? scope)
      (contains? scope task-scope)
      (= scope task-scope))))

(defn- at-of [events kind pick]
  (some->> events (filter #(= kind (:kind %))) seq pick :at))

(defn milestones
  "One instant per counted kind: first created, first started, last done."
  [{:keys [events]}]
  (into {}
        (filter (comp some? val))
        {:created (at-of events :created first)
         :started (at-of events :started first)
         :done    (at-of events :done last)}))

(m/=> milestones [:=> [:cat s/Timeline] [:map-of [:enum :created :started :done] s/Ms]])

(defn- month-marks [timeline zone window]
  (for [[kind at] (milestones timeline)
        :let [month (t/month-of at zone)]
        :when (contains? window month)]
    [month kind]))

(defn aggregate
  "Timelines + EvolutionQuery -> Evolution. Months are dense; a task counts once per kind."
  [timelines {:keys [scope from to zone]}]
  (let [months (t/months-between from to)
        window (set months)
        marked (->> timelines
                    (filter #(in-scope? scope %))
                    (map #(month-marks % zone window))
                    (filter seq))
        counts (reduce (fn [acc [month kind]] (update-in acc [month kind] inc))
                       (zipmap months (repeat zero))
                       (mapcat identity marked))
        rows   (mapv #(assoc (counts %) :month %) months)]
    {:scope  scope
     :from   from
     :to     to
     :tasks  (count marked)
     :months rows
     :totals (reduce (fn [acc row] (merge-with + acc (select-keys row [:created :started :done])))
                     zero rows)}))

(m/=> in-scope? [:=> [:cat [:or s/NonBlank [:set s/NonBlank]] s/Timeline] :boolean])
(m/=> aggregate [:=> [:cat [:sequential s/Timeline] s/EvolutionQuery] s/Evolution])
