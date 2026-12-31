;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.dsl.param-domain
  "Param-addressability domain for the batch DSL — which op params may carry
   machine references ($ref:...) and which carry prose stored verbatim.

   Stratum: pure leaf. No IO, no registry — takes a param key (or op map) and
   returns a role decision.

   The domain has exactly three inhabitants, closed:

     :param/meta         batch plumbing (:id :tool ...)   -> never walked
     :param/prose        human text                       -> $ref inside is
                                                             QUOTATION: no dep
                                                             collection, no
                                                             substitution
     :param/addressable  everything else                  -> $ref is a live
                                                             reference

   Mirrors hive-mcp.dsl.param-domain; the vocabulary is duplicated (not
   required) so the addon builds standalone against a pinned hive-mcp —
   coherence is pinned by a deferred cross-repo test."
  (:require [malli.core :as m]))

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def meta-param-keys
  "Batch plumbing keys — excluded from ref collection AND substitution."
  #{:id :tool :command :depends_on :wave})

(def prose-param-keys
  "Params that carry prose. A `$ref:` inside is quotation, not a reference."
  #{:content :description :title :message :prompt :query :text :task
    :commit_msg :reason})

;; =============================================================================
;; Value Objects
;; =============================================================================

(def ParamRole
  "The closed role vocabulary."
  [:enum :param/meta :param/prose :param/addressable])

(def ProseParamKey
  "A param key whose value is prose."
  (into [:enum] (sort prose-param-keys)))

(def MetaParamKey
  "A batch-plumbing param key."
  (into [:enum] (sort meta-param-keys)))

;; =============================================================================
;; Pure Calculations
;; =============================================================================

(defn param-role
  "Param key -> role. Total: every keyword gets exactly one role;
   meta wins over prose wins over addressable (the sets are disjoint,
   so order is belt-and-braces, not semantics)."
  [k]
  (cond
    (contains? meta-param-keys k)  :param/meta
    (contains? prose-param-keys k) :param/prose
    :else                          :param/addressable))

(defn ref-walkable-entries
  "op -> seq of [k v] whose values participate in ref collection and
   substitution: the :param/addressable entries only."
  [op]
  (filter (fn [[k _]] (= :param/addressable (param-role k))) op))

(defn prose-entries
  "op -> seq of [k v] that must survive compilation and execution verbatim."
  [op]
  (filter (fn [[k _]] (= :param/prose (param-role k))) op))

;; =============================================================================
;; Contracts (malli, Rung 2)
;; =============================================================================

(m/=> param-role [:=> [:cat :keyword] ParamRole])

(def ^:private OpMap
  "An op as the batch DSL carries it: keyword params to any value. nil reads
   as an op with no params."
  [:maybe [:map-of :keyword :any]])

(def ^:private Entries
  "The op's own [k v] entries, a subset of the input in its order."
  [:sequential [:tuple :keyword :any]])

(m/=> ref-walkable-entries [:=> [:cat OpMap] Entries])
(m/=> prose-entries [:=> [:cat OpMap] Entries])
