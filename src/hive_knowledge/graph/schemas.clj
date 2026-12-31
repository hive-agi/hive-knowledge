;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.graph.schemas
  "Shared malli shapes for the KG read-path m/=> contracts: edge tiers, the
   bounded edge reader and the graph.navigate.* tool surface.

   Data only. It defines no functions, so it adds nothing to the contract
   universe, and it requires no graph namespace, so any of them may require it.")

;; =============================================================================
;; Edges
;; =============================================================================

(def Edge
  "A KG edge as the host's Datahike store answers it. Open: the host may carry
   more attributes, and every attribute is optional because legacy edges lack
   some of them (source-type, predicate, scope)."
  [:map
   [:kg-edge/id {:optional true} [:maybe :string]]
   [:kg-edge/from {:optional true} [:maybe :string]]
   [:kg-edge/to {:optional true} [:maybe :string]]
   [:kg-edge/relation {:optional true} [:maybe :keyword]]
   [:kg-edge/confidence {:optional true} [:maybe number?]]
   [:kg-edge/scope {:optional true} [:maybe :string]]
   [:kg-edge/predicate {:optional true} [:maybe :string]]])

(def Edges
  "Any ordered run of edges."
  [:sequential Edge])

(def EdgeVec
  "A realised vector of edges (what the bounded reader always answers)."
  [:vector Edge])

(def AnyColl
  "An ordered or unordered collection."
  [:or [:sequential :any] [:set :any]])

(def Scope
  "A scope id, a collection of them, or nil for none."
  [:maybe [:or :string [:sequential :string] [:set :string]]])

;; =============================================================================
;; Tiers
;; =============================================================================

(def Tier
  "Provenance tier of an edge, most to least trusted."
  [:enum :curated :derived :statistical])

(def TierSet
  "A set of tiers (an expansion gate)."
  [:set Tier])

;; =============================================================================
;; Navigation wire
;; =============================================================================

(def McpText
  "An MCP text response."
  [:map [:type [:= "text"]] [:text :string]])

(def Direction
  "Traversal direction: adjacent-edges `case`s on exactly these."
  [:enum :outgoing :incoming :both])

(def FilterOpts
  "Quality gates for lookup/filter-edges."
  [:map
   [:min-confidence {:optional true} [:maybe number?]]
   [:exclude-relations {:optional true} [:maybe [:set :keyword]]]
   [:relations {:optional true} [:maybe [:set :keyword]]]])

(def NodeView
  "Per-edge client view relative to the current node."
  [:map
   [:node-id [:maybe :string]]
   [:confidence [:maybe number?]]
   [:scope [:maybe :string]]
   [:predicate {:optional true} :string]])

(def NodePreview
  "Compact node preview: type, at most five tags, first two content lines."
  [:map
   [:id :any]
   [:type :any]
   [:tags [:vector :any]]
   [:preview :string]])

(def RelationNames
  "Relation names as a caller hands them in (strings or keywords)."
  [:maybe [:or [:sequential [:or :string :keyword]] [:set [:or :string :keyword]]]])

(def WalkParams
  "outline / focus params."
  [:map
   [:start_node {:optional true} [:maybe :string]]
   [:direction {:optional true} [:maybe Direction]]
   [:max_depth {:optional true} [:maybe :int]]
   [:min_confidence {:optional true} [:maybe number?]]
   [:exclude_relations {:optional true} RelationNames]])

(def ExpandParams
  "expand params."
  [:map
   [:node_id {:optional true} [:maybe :string]]
   [:direction {:optional true} [:maybe Direction]]])

(def FrontierParams
  "frontier params."
  [:map
   [:around {:optional true} [:maybe :string]]
   [:seen {:optional true} [:maybe AnyColl]]
   [:min_confidence {:optional true} [:maybe number?]]
   [:relations {:optional true} RelationNames]])

(def SummarizeParams
  "summarize params."
  [:map [:ids {:optional true} [:maybe [:sequential :string]]]])

(def ExploreParams
  "explore params."
  [:map
   [:query {:optional true} [:maybe :string]]
   [:scope {:optional true} [:maybe :string]]
   [:limit {:optional true} [:maybe :int]]])

(def NeighborhoodParams
  "neighborhood params."
  [:map
   [:node_id {:optional true} [:maybe :string]]
   [:direction {:optional true} [:maybe Direction]]
   [:limit {:optional true} [:maybe :int]]])

(def OrientParams
  "orient params."
  [:map
   [:scope {:optional true} [:maybe :string]]
   [:limit {:optional true} [:maybe :int]]])

(def RelateParams
  "relate params."
  [:map
   [:from_node {:optional true} [:maybe :string]]
   [:to_node {:optional true} [:maybe :string]]])

(def DeepExploreParams
  "deep-explore params."
  [:map
   [:query {:optional true} [:maybe :string]]
   [:max_depth {:optional true} [:maybe :int]]
   [:min_confidence {:optional true} [:maybe number?]]
   [:direction {:optional true} [:maybe Direction]]
   [:scope {:optional true} [:maybe :string]]])

(def Route
  "Which traversal a neighbor view is projected for."
  [:enum :outline :focus :frontier])
