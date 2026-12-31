(ns hive-knowledge.dsl.macros
  "DSL macro expansion implementations for hive-mcp.

   Macros are compositions of verb sentences with control flow.
   They expand into multi-step DSL operations with auto-wired $ref dependencies.

   Built-in macros:
     forge!          — survey kanban → spawn lings → monitor
     catchup!        — session catchup → query axioms
     plan>kb         — plan-to-kanban → list resulting tasks
     plan>kb>forge!  — plan>to-kanban → forge! on results

   Registry keys:
     :dm/a — expand-forge! (forge!)
     :dm/b — expand-catchup! (catchup!)
     :dm/c — expand-plan>kb (plan>kb)
     :dm/d — expand-plan>kb>forge! (plan>kb>forge!)

   Architecture:
     [macro-verb params] → expand-macro → [[verb params]...]

   Design decision: 20260211213929-2be37853"
  (:require [malli.core :as m]))

;; =============================================================================
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;;
;; This file is part of hive-knowledge.
;;
;; See LICENSE.
;; =============================================================================

;; =============================================================================
;; Helper Functions
;; =============================================================================

(defn- step
  "Helper to create a DSL sentence with ID and dependencies.

   Args:
     verb    — DSL verb string (e.g., 'b?', 'a+')
     params  — parameter map for the verb
     id      — step identifier (for $ref references)
     deps    — optional vector of step IDs this depends on

   Returns:
     [verb (assoc params :id id :depends_on deps)]"
  ([verb params id]
   [verb (assoc params :id id)])
  ([verb params id deps]
   [verb (assoc params :id id :depends_on deps)]))

;; =============================================================================
;; Built-in Macro Implementations (Registry :dm/*)
;; =============================================================================

(defn expand-forge!
  "Survey kanban → spawn lings → monitor.

   Registry key: :dm/a
   Macro name: forge!

   Params:
     :vulcan  — KG-aware dependency filtering (default: false)
     :slots   — max concurrent lings (default: 5)
     :status  — kanban status to survey (default: \"todo\")

   Returns:
     Vector of [verb params] sentences with auto-wired dependencies."
  [{:keys [vulcan slots status]
    :or   {vulcan false slots 5 status "todo"}}]
  [(step "b?" {:status status} "forge-survey")
   (step "a+" {:type      "ling"
               :task      "$ref:forge-survey"
               :max_slots slots
               :vulcan    (boolean vulcan)}
         "forge-spawn" ["forge-survey"])
   (step "a?" {} "forge-monitor" ["forge-spawn"])])

(defn expand-catchup!
  "Session catchup → query axioms.

   Registry key: :dm/b
   Macro name: catchup!

   Params:
     :directory — working directory for scoping

   Returns:
     Vector of [verb params] sentences with auto-wired dependencies."
  [{:keys [directory]}]
  [(step "s<" (cond-> {}
                directory (assoc :directory directory))
         "catchup-session")
   (step "m?" {:type "axiom" :tags ["catchup-priority"]}
         "catchup-axioms" ["catchup-session"])])

(defn expand-plan>kb
  "Plan-to-kanban → list resulting tasks.

   Registry key: :dm/c
   Macro name: plan>kb

   Params:
     :plan_id   — memory entry ID containing the plan
     :plan_path — file path to plan (alternative to plan_id)

   Returns:
     Vector of [verb params] sentences with auto-wired dependencies."
  [{:keys [plan_id plan_path]}]
  [(step "b+" (cond-> {}
                plan_id   (assoc :plan_id plan_id)
                plan_path (assoc :plan_path plan_path))
         "plan-convert")
   (step "b?" {:status "todo"} "plan-list" ["plan-convert"])])

(defn expand-plan>kb>forge!
  "Plan-to-kanban → forge! on results.
   Composes plan>kb + forge! with automatic $ref wiring.

   Registry key: :dm/d
   Macro name: plan>kb>forge!

   Params:
     :plan_id   — memory entry ID containing the plan
     :plan_path — file path to plan (alternative to plan_id)
     :vulcan    — KG-aware dependency filtering (default: false)
     :slots     — max concurrent lings (default: 5)

   Returns:
     Vector of [verb params] sentences with auto-wired dependencies."
  [{:keys [plan_id plan_path vulcan slots]
    :or   {vulcan false slots 5}}]
  (let [plan-steps (expand-plan>kb {:plan_id plan_id :plan_path plan_path})]
    (into plan-steps
          [(step "a+" {:type      "ling"
                       :task      "$ref:plan-list"
                       :max_slots slots
                       :vulcan    (boolean vulcan)}
                 "forge-spawn" ["plan-list"])
           (step "a?" {} "forge-monitor" ["forge-spawn"])])))

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def MacroParams
  "Macro params as the multi tool hands them over: any keyword map, nil when
   the sentence carried none. Every expander destructures with defaults."
  [:maybe [:map-of :keyword :any]])

(def ExpandedSentence
  "One expanded step: [verb params], params carrying the step :id and, past
   the first step, the :depends_on ids it waits on."
  [:tuple [:string {:min 1}]
   [:map [:id [:string {:min 1}]]
    [:depends_on {:optional true} [:vector [:string {:min 1}]]]]])

(m/=> expand-forge! [:=> [:cat MacroParams] [:vector ExpandedSentence]])
(m/=> expand-catchup! [:=> [:cat MacroParams] [:vector ExpandedSentence]])
(m/=> expand-plan>kb [:=> [:cat MacroParams] [:vector ExpandedSentence]])
(m/=> expand-plan>kb>forge! [:=> [:cat MacroParams] [:vector ExpandedSentence]])
