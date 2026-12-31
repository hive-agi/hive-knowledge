;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.task-timeline.schema
  "Value objects of the task-timeline read model.")

(def NonBlank [:string {:min 1 :gen/max 12}])

(def Ms "Epoch milliseconds." [:int {:min 0 :max 4102444800000}])

(def TimeLike
  "What a source may hand over as a time; unparseable reads as absent."
  [:or Ms inst? :string])

(def Status [:maybe :keyword])

(def EventKind [:enum :created :started :moved :done :deleted :archived :log-access])

(def Source [:enum :kanban :mutation-log :archive])

(def TimelineEvent
  [:map {:closed true}
   [:task-id NonBlank]
   [:at Ms]
   [:kind EventKind]
   [:from {:optional true} Status]
   [:to {:optional true} Status]
   [:source Source]])

(def Derived
  [:map {:closed true}
   [:lead-time-ms [:maybe Ms]]
   [:cycle-time-ms [:maybe Ms]]
   [:reopened? :boolean]
   [:touches [:int {:min 0}]]])

(def Task
  [:map
   [:id NonBlank]
   [:title {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:status {:optional true} Status]])

(def Timeline
  [:map {:closed true}
   [:task Task]
   [:events [:vector TimelineEvent]]
   [:derived Derived]])

;; --- source rows: the port contract ------------------------------------------

(def KanbanEntry
  [:map
   [:id NonBlank]
   [:title {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:status {:optional true} Status]
   [:created {:optional true} [:maybe TimeLike]]
   [:started {:optional true} [:maybe TimeLike]]])

(def MutationOp [:enum :kanban-move :kanban-done :kanban-delete :log-access])

(def Mutation
  [:map
   [:task-id NonBlank]
   [:op MutationOp]
   [:at TimeLike]
   [:from {:optional true} Status]
   [:to {:optional true} Status]])

(def ArchiveRow
  [:map
   [:task-id NonBlank]
   [:title {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:completed-at {:optional true} [:maybe TimeLike]]
   [:archived-at {:optional true} [:maybe TimeLike]]])

(def TaskSources
  "Everything known about one task; any key may be absent."
  [:map
   [:entry {:optional true} [:maybe KanbanEntry]]
   [:mutations {:optional true} [:maybe [:sequential {:gen/max 6} Mutation]]]
   [:archive {:optional true} [:maybe ArchiveRow]]])

;; --- evolution ---------------------------------------------------------------

(def Month [:re #"^\d{4}-(0[1-9]|1[0-2])$"])

(def EvolutionQuery
  [:map
   [:scope [:or NonBlank [:set NonBlank]]]
   [:from Month]
   [:to Month]
   [:zone {:optional true} :string]])

(def MonthCounts
  [:map {:closed true}
   [:month Month]
   [:created [:int {:min 0}]]
   [:started [:int {:min 0}]]
   [:done [:int {:min 0}]]])

(def Evolution
  [:map {:closed true}
   [:scope [:or NonBlank [:set NonBlank]]]
   [:from Month]
   [:to Month]
   [:tasks [:int {:min 0}]]
   [:months [:vector MonthCounts]]
   [:totals [:map {:closed true}
             [:created [:int {:min 0}]]
             [:started [:int {:min 0}]]
             [:done [:int {:min 0}]]]]])
