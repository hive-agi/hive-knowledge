;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.graph.edge-tiers
  "Provenance tiers for KG edges — single source of truth, pure, zero deps.

   ## The distinction

   The KG mixes hand-authored assertions with machine-manufactured ones at a
   ~1:20 ratio. `:co-accessed` (batch-recall co-occurrence) and `:projects-to`
   (synthetic → raw-memory projection) together are ~76% of all edges. A graph
   walk that treats them like an author's `:implements` lets a coincidence
   promote an unrelated entry into the user's results.

   Three tiers, most→least trusted:

     :curated      an author asserted it
     :derived      a machine derived it from real structure (code analysis)
     :statistical  a machine noticed a co-occurrence

   ## How a tier is computed

   Tier is a pure function of the edge, computed at READ time. No migration,
   no writes, no new stored field.

   Two signals, and we take the LESS-trusted of the two (fail closed):

     source-type  `:kg-edge/source-type` ∈ #{:manual :automated :inferred
                  :co-access} (hive-mcp schema.clj). OPTIONAL on the edge —
                  legacy edges lack it entirely, which is why it cannot be the
                  only signal.
     relation     the relation keyword, via `relation-tiers` below.

   Taking the min means neither signal can launder an edge upward: an edge
   stamped `:manual` but carrying relation `:co-accessed` is still statistical,
   and a carto-generated `:implements` (source-type `:automated`) is `:derived`,
   not `:curated`.

   ## Fail closed

   `default-tier` is `:statistical`. An unknown or future relation cannot
   silently pull nodes into an expansion window. Defaulting the other way is
   precisely how `:projects-to` (681k machine edges) acquired a higher
   activation weight than `:co-accessed`.

   ## Open vocabulary

   `hive-mcp.knowledge-graph.schema/register-relation-type!` makes the relation
   vocabulary open. `register-relation-tier!` is the matching seam: an addon
   registering a relation should register its tier at the same place. Unregistered
   ⇒ `:statistical` ⇒ inert by default, never silently trusted."
  (:require [hive-contracts.lattice :as lat]
            [malli.core :as m]
            [hive-knowledge.graph.schemas :as gs]))

;; =============================================================================
;; Tier lattice
;; =============================================================================

(def ^:const tier-order
  "Trust ranking. Higher = more trusted. Used to take the min of two signals."
  {:statistical 0
   :derived     1
   :curated     2})

(def ^:const default-tier
  "Tier of an edge we cannot classify. FAIL CLOSED — an unknown relation is
   assumed to be machine noise, not an author's assertion."
  :statistical)

(def trust-lattice
  "The trust chain as a meet-semilattice. nil is the IDENTITY — an absent
   signal must not drag a known tier down — and the chain has no absorbing
   element."
  (lat/ranked-chain tier-order nil))

(defn- least-trusted
  "The less-trusted of two tiers. nil is identity."
  [a b]
  (lat/meet trust-lattice a b))

;; =============================================================================
;; Signal 1 — relation keyword
;; =============================================================================

(def ^:private core-relation-tiers
  "Relation → tier for the core vocabulary.

   `:relates` is `:statistical` DELIBERATELY: it is the OPEN free-text-predicate
   relation (hive-mcp schema.clj:18-23) whose documented structural weight is the
   0.3 fallback. It is a catch-all, not an assertion of provenance, so it does not
   get default-expansion trust. Callers who want it can opt in via :tiers.

   `:depends-on` / `:derived-from` are `:derived`: machine-produced, but from real
   code structure rather than co-occurrence. They stay inside the default
   expansion gate."
  {:implements   :curated
   :supersedes   :curated
   :refines      :curated
   :contradicts  :curated
   :applies-to   :curated

   :depends-on   :derived
   :derived-from :derived

   :co-accessed  :statistical
   :projects-to  :statistical
   :relates      :statistical})

(defonce ^:private relation-tier-extensions
  (atom {}))

(defn register-relation-tier!
  "Register the tier of an addon-contributed relation. Call this wherever you
   call `schema/register-relation-type!` — an unregistered relation is
   `:statistical` and will not expand by default."
  [relation tier]
  {:pre [(contains? tier-order tier)]}
  (swap! relation-tier-extensions assoc (keyword relation) tier)
  tier)

(defn relation-tiers
  "The live relation → tier map (core ∪ addon extensions)."
  []
  (merge core-relation-tiers @relation-tier-extensions))

(defn relation-tier
  "Tier implied by a relation keyword alone. `default-tier` when unknown."
  [relation]
  (get (relation-tiers) (keyword relation) default-tier))

;; =============================================================================
;; Signal 2 — source-type provenance (optional on the edge)
;; =============================================================================

(def ^:const source-type-tiers
  "`:kg-edge/source-type` → tier. See hive-mcp schema.clj source-types."
  {:manual    :curated
   :automated :derived
   :inferred  :derived
   :co-access :statistical})

(defn source-type-tier
  "Tier implied by an edge's `:source-type`, or nil when absent/unrecognised.
   nil means 'no signal' — the relation decides alone."
  [source-type]
  (when source-type
    (get source-type-tiers (keyword source-type))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn tier-of
  "Tier of an edge, given its relation and (optional) source-type.
   The two signals compose by least-trust: neither can launder an edge upward."
  ([relation] (tier-of relation nil))
  ([relation source-type]
   (or (least-trusted (relation-tier relation)
                      (source-type-tier source-type))
       default-tier)))

(defn edge-tier
  "Tier of an edge map. Accepts the IKGMem shape (`:relation` / `:source-type`)
   and the raw Datahike shape (`:kg-edge/relation` / `:kg-edge/source-type`)."
  [edge]
  (tier-of (or (:relation edge) (:kg-edge/relation edge))
           (or (:source-type edge) (:kg-edge/source-type edge))))

(def ^:const default-expansion-tiers
  "Tiers a graph walk follows unless the caller says otherwise.

   Excludes `:statistical` — that is the whole point: a co-access coincidence
   must not promote its neighbour into a user-facing result. Callers that want
   the full graph (audit, exploration) pass `:tiers` explicitly."
  #{:curated :derived})

(defn expansion-edge?
  "Does this edge map belong to one of `tiers`? `tiers` nil ⇒ default gate."
  ([edge] (expansion-edge? edge default-expansion-tiers))
  ([edge tiers]
   (contains? (or tiers default-expansion-tiers) (edge-tier edge))))

(defn statistical-relations
  "The relations currently tiered `:statistical` — the set to hand to
   `lookup/filter-edges :exclude-relations` as a traversal default.

   NOTE this is relation-only (it cannot see per-edge source-type), so it is the
   coarse gate for the traverse tools. `expansion-edge?` is the exact one."
  []
  (into #{}
        (comp (filter (fn [[_ t]] (= :statistical t)))
              (map key))
        (relation-tiers)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private RelationIn
  "A relation as callers hand it in: keyword, string, or nil (unknown)."
  [:maybe [:or :keyword :string]])

(m/=> register-relation-tier! [:=> [:cat [:or :keyword :string] gs/Tier] gs/Tier])
(m/=> relation-tiers [:=> [:cat] [:map-of :keyword gs/Tier]])
(m/=> relation-tier [:=> [:cat RelationIn] gs/Tier])
(m/=> source-type-tier [:=> [:cat RelationIn] [:maybe gs/Tier]])
(m/=> tier-of [:function
               [:=> [:cat RelationIn] gs/Tier]
               [:=> [:cat RelationIn RelationIn] gs/Tier]])
(m/=> edge-tier [:=> [:cat :map] gs/Tier])
(m/=> expansion-edge? [:function
                       [:=> [:cat :map] :boolean]
                       [:=> [:cat :map [:maybe gs/TierSet]] :boolean]])
(m/=> statistical-relations [:=> [:cat] [:set :keyword]])
