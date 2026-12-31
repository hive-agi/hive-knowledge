;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.schemas
  "Shared malli shapes for the kanban m/=> contracts.

   Data only. It defines no functions, so it adds nothing to the contract
   universe, and it requires no kanban namespace, so any of them may require it.")

;; =============================================================================
;; Railway + wire
;; =============================================================================

(def OkResult
  "A hive-dsl ok Result."
  [:map [:ok :any]])

(def ErrResult
  "A hive-dsl err Result. The tag is normally a keyword, but r/err merges its
   detail map over the tag, so a detail carrying :error replaces it."
  [:map [:error :any]])

(def Result
  "Either railway track."
  [:or OkResult ErrResult])

(def ContextError
  "A context-for-task error Result: tag drawn from types/error-tags."
  [:map [:error [:enum :ctx/no-deps :ctx/timeout :ctx/store-failed
                 :ctx/empty-input :ctx/search-failed :ctx/enrich-failed
                 :ctx/kg-failed]]])

(def McpText
  "An MCP text response."
  [:map [:type [:= "text"]] [:text :string]])

;; =============================================================================
;; context-for-task
;; =============================================================================

(def Ports
  "A context-for-task port bundle. Every port is optional: a missing port
   degrades the step that needs it instead of throwing."
  [:maybe
   [:map
    [:memory-search {:optional true} :any]
    [:enrichment {:optional true} :any]
    [:context-store {:optional true} :any]
    [:kg-gather {:optional true} :any]
    [:kg-facade {:optional true} :any]]])

(def FullPorts
  "The bundle adapters/default-ports builds: every port present."
  [:map
   [:memory-search :some]
   [:enrichment :some]
   [:context-store :some]
   [:kg-gather :some]
   [:kg-facade :some]])

(def LegacyContext
  "The plain-map wire shape context-for-task returns for one task."
  [:map
   [:ctx-refs :any]
   [:kg-node-ids :any]
   [:summary :any]
   [:token-estimate :any]
   [:stats :any]])

(def BatchContext
  "The plain-map wire shape for a batch: task-id -> context, no :stats."
  [:map-of :any [:map [:ctx-refs :any] [:kg-node-ids :any]
                 [:summary :any] [:token-estimate :any]]])

(def Keywords
  "scoring/extract-keywords output."
  [:map
   [:keywords [:vector :string]]
   [:file-paths [:vector :string]]
   [:tags [:vector :string]]])

(def Ranked
  "scoring/merge-and-rank output."
  [:map
   [:entries [:vector [:map [:id :any] [:type :any] [:preview :any]
                       [:distance :any] [:score [:double {:min 0.0 :max 1.0}]]]]]
   [:kg-node-ids [:vector :any]]])

(def PipelineCtx
  "An interceptor-pipeline context map (see events.pipeline ns doc)."
  [:map
   [:coeffects {:optional true} :map]
   [:state {:optional true} :map]
   [:error {:optional true} :any]
   [:result {:optional true} :any]
   [:events {:optional true} [:maybe [:sequential :any]]]
   [:timings {:optional true} :map]])

(def Interceptor
  "A hive-events interceptor map."
  [:map [:id :keyword] [:before {:optional true} ifn?]])

;; =============================================================================
;; kanban lifecycle
;; =============================================================================

(def KgEdges
  "Outgoing + incoming KG edges captured for a task."
  [:map
   [:outgoing [:maybe [:sequential :any]]]
   [:incoming [:maybe [:sequential :any]]]])

(def EdgesCreated
  "What an enrich-on-* step answers: nil when it did nothing."
  [:maybe [:map [:edges-created nat-int?]]])

(def TaskDepth
  "Depth metrics for one task."
  [:map
   [:edge-count nat-int?]
   [:decision-links nat-int?]
   [:file-links nat-int?]
   [:task-deps nat-int?]
   [:cluster-id :any]
   [:depth-score [:double {:min 0.0 :max 1.0}]]
   [:indicator [:enum "." ".." ":." "::" "*"]]])

(def MilestoneProgress
  "What milestone-progress answers. :title is absent when there are no
   children or the lookup failed."
  [:map
   [:milestone-id :any]
   [:title {:optional true} :any]
   [:total nat-int?]
   [:done nat-int?]
   [:percent [:double {:min 0.0 :max 100.0}]]
   [:status [:enum :incomplete :complete :no-children :error]]])

(def BoundaryFilter
  "What milestone-boundary-filter answers."
  [:map
   [:tasks [:maybe [:sequential :any]]]
   [:excluded-count :int]
   [:reason [:maybe :string]]])

(def PipelineInput
  "The task map fetch/entry->pipeline-input projects for pipeline/run."
  [:map
   [:id :any]
   [:title :any]
   [:description :any]
   [:scope :any]
   [:file-hints [:= []]]])
