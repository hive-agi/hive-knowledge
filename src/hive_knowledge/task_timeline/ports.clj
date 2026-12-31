;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.ports
  "Source ports of the task-timeline read model, and the Sources value that carries them."
  (:require [hive-knowledge.task-timeline.schema :as s]
            [malli.core :as m]))

(defprotocol IKanbanEntries
  (entries-by-id [this task-ids] "Seq of schema/KanbanEntry for the ids that exist.")
  (entries-in-scope [this query] "Seq of schema/KanbanEntry matching a schema/EvolutionQuery."))

(defprotocol IMutationLog
  (mutations-for [this task-ids] "Seq of schema/Mutation over all the ids."))

(defprotocol IDoneArchive
  (archived-for [this task-ids] "Seq of schema/ArchiveRow over all the ids."))

(def Sources
  "Providers as data; an absent key is an absent source."
  [:map {:closed true}
   [:kanban {:optional true} [:maybe [:fn #(satisfies? IKanbanEntries %)]]]
   [:mutations {:optional true} [:maybe [:fn #(satisfies? IMutationLog %)]]]
   [:archive {:optional true} [:maybe [:fn #(satisfies? IDoneArchive %)]]]])

(defn sources?
  [x]
  (m/validate Sources x))

(m/=> sources? [:=> [:cat :any] :boolean])

(def TaskIds [:sequential s/NonBlank])


;; An absent source is `nil`, not a Noop record: the read path stays a plain
;; protocol call, and nil answers empty the same way a missing service does.
(extend-protocol IKanbanEntries
  nil
  (entries-by-id [_ _] [])
  (entries-in-scope [_ _] []))

(extend-protocol IMutationLog
  nil
  (mutations-for [_ _] []))

(extend-protocol IDoneArchive
  nil
  (archived-for [_ _] []))
