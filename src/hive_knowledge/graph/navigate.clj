;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.navigate
  "Façade over graph.navigate.* submodules — progressive KG exploration.

   Original navigate.clj (524 LOC) decomposed by SLAP (refactor plan
   P0 hotspot 06) into:

     navigate.lookup    — IO bridges + JSON helpers + edge/neighbor
                          adapters + node-preview (primitive layer)
     navigate.traverse  — single-step BFS: outline / focus / expand /
                          frontier / summarize
     navigate.paths     — composite path ops: relate / deep-explore
     navigate.shape     — topology composites: explore / neighborhood
                          / orient

   This ns re-exports the same public surface so every
   `hive-knowledge.graph.navigate/handle-*` callsite keeps resolving.

   Progressive KG exploration — tree-growth navigation. Instead of
   dumping 1773 nodes at depth-3, these operations let agents explore
   the graph iteratively with quality gates."
  (:require [hive-knowledge.graph.navigate.lookup :as lookup]
            [hive-knowledge.graph.navigate.traverse :as traverse]
            [hive-knowledge.graph.navigate.paths :as paths]
            [hive-knowledge.graph.navigate.shape :as shape]
            [hive-knowledge.graph.schemas :as gs]
            [malli.core :as m]))

;; =============================================================================
;; Re-exports — traversal
;; =============================================================================

(defn handle-outline "See hive-knowledge.graph.navigate.traverse/handle-outline." [& args] (apply traverse/handle-outline args))

(defn handle-focus "See hive-knowledge.graph.navigate.traverse/handle-focus." [& args] (apply traverse/handle-focus args))

(defn handle-expand "See hive-knowledge.graph.navigate.traverse/handle-expand." [& args] (apply traverse/handle-expand args))

(defn handle-frontier "See hive-knowledge.graph.navigate.traverse/handle-frontier." [& args] (apply traverse/handle-frontier args))

(defn handle-summarize "See hive-knowledge.graph.navigate.traverse/handle-summarize." [& args] (apply traverse/handle-summarize args))

;; =============================================================================
;; Re-exports — composites
;; =============================================================================

(defn handle-explore "See hive-knowledge.graph.navigate.shape/handle-explore." [& args] (apply shape/handle-explore args))

(defn handle-neighborhood "See hive-knowledge.graph.navigate.shape/handle-neighborhood." [& args] (apply shape/handle-neighborhood args))

(defn handle-relate "See hive-knowledge.graph.navigate.paths/handle-relate." [& args] (apply paths/handle-relate args))

(defn handle-deep-explore "See hive-knowledge.graph.navigate.paths/handle-deep-explore." [& args] (apply paths/handle-deep-explore args))

(defn handle-orient "See hive-knowledge.graph.navigate.shape/handle-orient." [& args] (apply shape/handle-orient args))

;; =============================================================================
;; Re-exports — shared graph helpers (used by digest_tools et al)
;; =============================================================================

(defn adjacent-edges "See hive-knowledge.graph.navigate.lookup/adjacent-edges." [& args] (apply lookup/adjacent-edges args))

(defn filter-edges "See hive-knowledge.graph.navigate.lookup/filter-edges." [& args] (apply lookup/filter-edges args))

;; Contracts mirror each owner's m/=> (navigate.traverse/shape/paths/lookup):
;; the delegating defns are public fns the contract-coverage gates count.
(m/=> handle-outline [:=> [:cat gs/WalkParams] gs/McpText])
(m/=> handle-focus [:=> [:cat gs/WalkParams] gs/McpText])
(m/=> handle-expand [:=> [:cat gs/ExpandParams] gs/McpText])
(m/=> handle-frontier [:=> [:cat gs/FrontierParams] gs/McpText])
(m/=> handle-summarize [:=> [:cat gs/SummarizeParams] gs/McpText])
(m/=> handle-explore [:=> [:cat gs/ExploreParams] gs/McpText])
(m/=> handle-neighborhood [:=> [:cat gs/NeighborhoodParams] gs/McpText])
(m/=> handle-relate [:=> [:cat gs/RelateParams] :map])
(m/=> handle-deep-explore [:=> [:cat gs/DeepExploreParams] gs/McpText])
(m/=> handle-orient [:=> [:cat gs/OrientParams] gs/McpText])
(m/=> adjacent-edges [:=> [:cat :any gs/Direction] gs/Edges])
(m/=> filter-edges [:=> [:cat [:maybe gs/Edges] gs/FilterOpts] [:maybe gs/Edges]])
