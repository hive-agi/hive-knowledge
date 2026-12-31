(ns hive-knowledge.graph.cross-pollination
  "Cross-pollination intelligence: scoring, candidacy, and promotion strategy.

   Licence: see LICENSE.

   L3+ algorithms for determining when and how to auto-promote
   memory entries based on cross-project access patterns."
  (:require [malli.core :as m]
            [hive-knowledge.crystal.scope :as scope]))

;; =============================================================================
;; Local Helpers (decoupled from hive-mcp.crystal.core)
;; =============================================================================

(def ^:private recall-weights
  "Default recall weights. Mirrors hive-mcp.crystal.core/recall-weights."
  {:cross-project 3.0})

(defn- cross-pollination-count
  "Count distinct project-scope tags on an entry.
   Scope tags follow the pattern 'xpoll:project:<project-id>' (see
   hive-knowledge.crystal.scope); duplicates count once, non-strings are ignored."
  [entry]
  (scope/scope-count {:tags (filterv string? (or (:tags entry) []))}))

;; =============================================================================
;; Cross-Pollination Scoring (L3+)
;; =============================================================================

(defn cross-pollination-score
  "Calculate promotion score contribution from cross-pollination.

   Each distinct cross-project access contributes the :cross-project recall weight.
   Multiple projects accessing the same entry is a strong signal of universal value.

   entry: {:tags [string]}

   Returns: float score contribution"
  [entry]
  (let [n-projects (cross-pollination-count entry)
        weight (:cross-project recall-weights 3.0)]
    (* (double n-projects) weight)))
(m/=> cross-pollination-score [:=> [:cat :map] :double])

(defn cross-pollination-candidate?
  "Predicate: is this entry eligible for cross-pollination auto-promotion?

   Requirements:
   - Accessed from 2+ distinct projects (meaningful cross-pollination)
   - Not already permanent duration
   - Not an axiom (axioms are manually managed)

   entry: {:tags [string] :duration string :type string}
   opts: {:min-projects int (default 2)}"
  ([entry] (cross-pollination-candidate? entry {}))
  ([entry {:keys [min-projects] :or {min-projects 2}}]
   (and (>= (cross-pollination-count entry) min-projects)
        (not= (:duration entry) "permanent")
        (not= (:type entry) "axiom"))))
(m/=> cross-pollination-candidate?
  [:function
   [:=> [:cat :map] :boolean]
   [:=> [:cat :map [:map {:optional true} [:min-projects {:optional true} :int]]] :boolean]])

(defn cross-pollination-promotion-tiers
  "Calculate how many tiers to promote based on cross-pollination breadth.

   - 2 projects: +1 tier (e.g., short -> medium)
   - 3 projects: +2 tiers (e.g., short -> long)
   - 4+ projects: promote to permanent (universal knowledge)

   entry: {:tags [string]}

   Returns: int number of tiers to promote (0 if not a candidate)"
  [entry]
  (let [n (cross-pollination-count entry)]
    (cond
      (>= n 4) 4
      (>= n 3) 2
      (>= n 2) 1
      :else 0)))
(m/=> cross-pollination-promotion-tiers [:=> [:cat :map] [:int {:min 0 :max 4}]])

;; =============================================================================
;; Cross-Branch Pollination (L3+)
;; =============================================================================
;;
;; Analogous to cross-project scoring, but for ling branches.
;; Entries modified by 2+ lings are candidates for promotion —
;; they represent knowledge validated by multiple agents.

(defn- cross-ling-count
  "Count distinct lings that touched an entry.
   Ling tags follow the pattern 'ling:<id>'."
  [entry]
  (count (filter #(and (string? %) (.startsWith ^String % "ling:"))
                 (or (:tags entry) []))))

(defn cross-branch-score
  "Calculate promotion score contribution from cross-branch access.

   Entries that appear in multiple ling branches get a promotion signal,
   analogous to cross-project scoring. Multiple lings validating
   the same knowledge is a strong signal of correctness.

   entry: {:tags [string]}

   Returns: float score contribution

   Registry key: :gx/branch-score"
  [entry]
  (let [n-lings (cross-ling-count entry)
        weight (:cross-project recall-weights 3.0)]
    ;; Slightly lower weight than cross-project (branches are less independent)
    (* (double n-lings) weight 0.7)))
(m/=> cross-branch-score [:=> [:cat :map] :double])

(defn cross-branch-candidate?
  "Predicate: is this entry eligible for cross-branch promotion?

   Requirements:
   - Accessed/modified by 2+ distinct lings (meaningful cross-branch validation)
   - Not already permanent duration
   - Not an axiom

   entry: {:tags [string] :duration string :type string}
   opts: {:min-lings int (default 2)}

   Registry key: :gx/branch-candidate?"
  ([entry] (cross-branch-candidate? entry {}))
  ([entry {:keys [min-lings] :or {min-lings 2}}]
   (and (>= (cross-ling-count entry) min-lings)
        (not= (:duration entry) "permanent")
        (not= (:type entry) "axiom"))))
(m/=> cross-branch-candidate?
  [:function
   [:=> [:cat :map] :boolean]
   [:=> [:cat :map [:map {:optional true} [:min-lings {:optional true} :int]]] :boolean]])
