;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.fold
  "Pure promote + fold: source rows -> events -> one Timeline."
  (:require [hive-knowledge.task-timeline.schema :as s]
            [hive-knowledge.task-timeline.time :as t]
            [malli.core :as m]))

(def default-dedupe-window-ms 120000)

(def ^:private started-statuses #{:inprogress :doing :in-progress})
(def ^:private done-statuses #{:done})

(def ^:private kind-rank
  {:created 0 :started 1 :moved 2 :done 3 :archived 4 :deleted 5})

(def ^:private source-rank
  {:mutation-log 0 :kanban 1 :archive 2})

;; --- promote -----------------------------------------------------------------

(defn- event [task-id at kind source extra]
  (when-let [ms (t/->ms at)]
    (merge {:task-id task-id :at ms :kind kind :source source}
           (into {} (filter (comp some? val)) extra))))

(defn kanban-events
  [{:keys [id created started]}]
  (into [] (remove nil?)
        [(event id created :created :kanban {:to :todo})
         (event id started :started :kanban {:from :todo :to :inprogress})]))

(defn- move-kind [to]
  (cond (started-statuses to) :started
        (done-statuses to)    :done
        :else                 :moved))

(defn mutation-event
  [{:keys [task-id op at from to]}]
  (case op
    :kanban-move   (event task-id at (move-kind to) :mutation-log {:from from :to to})
    :kanban-done   (event task-id at :done :mutation-log {:from from :to :done})
    :kanban-delete (event task-id at :deleted :mutation-log {:from from})
    :log-access    (event task-id at :log-access :mutation-log {})
    nil))

(m/=> mutation-event [:=> [:cat s/Mutation] [:maybe s/TimelineEvent]])

(defn mutation-events
  [rows]
  (into [] (keep mutation-event) rows))

(defn archive-events
  [{:keys [task-id completed-at archived-at]}]
  (into [] (remove nil?)
        [(event task-id completed-at :done :archive {:to :done})
         (event task-id archived-at :archived :archive {})]))

;; --- fold --------------------------------------------------------------------

(defn order
  [events]
  (vec (sort-by (juxt :at (comp kind-rank :kind) (comp source-rank :source)) events)))

(defn dedupe-events
  "Collapse consecutive same-kind events within `window-ms` of the kept one. Expects ordered input."
  ([events] (dedupe-events events default-dedupe-window-ms))
  ([events window-ms]
   (reduce (fn [kept e]
             (let [prev (peek kept)]
               (if (and prev
                        (= (:kind prev) (:kind e))
                        (<= (- (:at e) (:at prev)) window-ms))
                 kept
                 (conj kept e))))
           [] events)))

(m/=> dedupe-events [:function
                     [:=> [:cat [:sequential s/TimelineEvent]] [:vector s/TimelineEvent]]
                     [:=> [:cat [:sequential s/TimelineEvent] [:int {:min 0}]] [:vector s/TimelineEvent]]])

(defn- first-at [events kind]
  (some #(when (= kind (:kind %)) (:at %)) events))

(defn- last-at [events kind]
  (first-at (rseq (vec events)) kind))

(defn- span [from to]
  (when (and from to (<= from to)) (- to from)))

(defn- reopened? [events]
  (boolean
   (some #{:started :moved}
         (map :kind (rest (drop-while #(not= :done (:kind %)) events))))))

(defn derive-metrics
  "Expects ordered, deduped events."
  [events]
  (let [done (last-at events :done)]
    {:lead-time-ms  (span (first-at events :created) done)
     :cycle-time-ms (span (first-at events :started) done)
     :reopened?     (reopened? events)
     :touches       (count (filter (comp #{:started :moved :done :deleted} :kind) events))}))

(defn- final-status [events]
  (some (fn [{:keys [kind to]}]
          (case kind
            :deleted :deleted
            (:done :started :moved :created) to
            nil))
        (rseq (vec events))))

(defn- task-id-of [{:keys [entry mutations archive]}]
  (or (:id entry) (:task-id archive) (:task-id (first mutations))))

(defn- task-of [id {:keys [entry archive]} events]
  (into {:id id}
        (filter (comp some? val))
        {:title  (or (:title entry) (:title archive))
         :scope  (or (:scope entry) (:scope archive))
         :status (or (:status entry) (final-status events))}))

(defn fold-timeline
  "TaskSources -> Timeline, or nil when no source names the task."
  ([task-sources] (fold-timeline task-sources {}))
  ([{:keys [entry mutations archive] :as task-sources} {:keys [dedupe-window-ms]}]
   (when-let [id (task-id-of task-sources)]
     (let [events (-> (concat (when entry (kanban-events entry))
                              (mutation-events mutations)
                              (when archive (archive-events archive)))
                      (->> (filter #(= id (:task-id %))))
                      order
                      (dedupe-events (or dedupe-window-ms default-dedupe-window-ms)))]
       {:task    (task-of id task-sources events)
        :events  events
        :derived (derive-metrics events)}))))

(m/=> kanban-events [:=> [:cat s/KanbanEntry] [:vector s/TimelineEvent]])
(m/=> mutation-events [:=> [:cat [:maybe [:sequential s/Mutation]]] [:vector s/TimelineEvent]])
(m/=> archive-events [:=> [:cat s/ArchiveRow] [:vector s/TimelineEvent]])
(m/=> order [:=> [:cat [:sequential s/TimelineEvent]] [:vector s/TimelineEvent]])
(m/=> derive-metrics [:=> [:cat [:sequential s/TimelineEvent]] s/Derived])
(m/=> fold-timeline [:function
                     [:=> [:cat s/TaskSources] [:maybe s/Timeline]]
                     [:=> [:cat s/TaskSources :map] [:maybe s/Timeline]]])
