;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.domain
  "Pure domain logic for kanban — ADT definitions + move classification.

   SRP: decision logic only. No I/O, no Chroma, no KG.
   DIP: depends on ADT abstractions (hive-dsl), not concrete infra.

   ADTs defined here (not in hive-dsl — FOSS boundary):
     TaskStatus    — board column states
     TaskKind      — task classification (affects lifecycle behavior)
     MoveEffect    — classified effect of a kanban move
     CascadeOutcome — result of an epic cascade operation"
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [hive-dsl.result.taxonomy :as taxonomy]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Domain ADTs
;; =============================================================================

;; Value Object: task lifecycle states
(defadt TaskStatus
  "Kanban board column states."
  :task/todo
  :task/doing
  :task/review
  :task/done)

;; Value Object: task classification (affects lifecycle behavior)
(defadt TaskKind
  "Task classification — determines move strategy."
  :task/regular
  :task/epic
  :task/milestone)

;; Command: what happens when a task moves
(defadt MoveEffect
  "Effect produced by a kanban move — classified before execution.
   `:move/none` is an update that carries no status transition."
  [:move/standard      {:task-id string? :new-status keyword?}]
  [:move/cascade       {:epic-id string? :new-status keyword?}]
  [:move/done-history  {:task-id string?}]
  :move/none)

;; Result: cascade outcome
(defadt CascadeOutcome
  "Outcome of an epic cascade operation."
  [:cascade/success     {:cascaded nat-int? :skipped nat-int?}]
  [:cascade/partial     {:cascaded nat-int? :skipped nat-int? :errors nat-int?}]
  :cascade/no-children)

;; =============================================================================
;; Error Taxonomy — kanban-specific error categories
;; =============================================================================

(taxonomy/register!
 #{:kanban/task-not-found
   :kanban/invalid-transition
   :kanban/cascade-failed
   :kanban/enrichment-failed
   :kanban/chroma-unavailable
   :kanban/kg-unavailable})

;; =============================================================================
;; Pure Domain Logic
;; =============================================================================

(defn- status-name
  "Normalise a raw status to its bare name string, or nil when absent.
   Accepts a string (\"todo\"), a keyword or symbol (:todo, :task/todo) or nil,
   so in-process callers passing keywords classify the same as MCP callers
   passing JSON strings. Any other value is rendered with str."
  [new-status]
  (cond
    (nil? new-status)     nil
    (string? new-status)  new-status
    (ident? new-status)   (name new-status)
    :else                 (str new-status)))

(defn classify-move
  "Classify a kanban move into a MoveEffect ADT.
   Pure function: task-kind is pre-resolved by caller.
   new-status is the raw status from params: a string, a keyword or nil.
   nil or blank means the update carries no status transition and classifies
   as :move/none."
  [task-id new-status task-kind]
  (let [s (status-name new-status)]
    (if (str/blank? s)
      (move-effect :move/none)
      (let [status-kw (keyword "task" s)
            status    (->task-status status-kw)]
        (if-not status
          ;; Unknown status — treat as standard move (graceful degradation)
          (move-effect :move/standard {:task-id task-id :new-status status-kw})
          (adt-case TaskStatus status
                    :task/done   (move-effect :move/done-history {:task-id task-id})
                    :task/doing  (if (= :task/epic (:adt/variant task-kind))
                                   (move-effect :move/cascade {:epic-id task-id :new-status :task/doing})
                                   (move-effect :move/standard {:task-id task-id :new-status :task/doing}))
                    :task/review (move-effect :move/standard {:task-id task-id :new-status :task/review})
                    :task/todo   (move-effect :move/standard {:task-id task-id :new-status :task/todo})))))))

(defn resolve-task-kind
  "Determine TaskKind from Chroma tags. Pure — takes tags, not task-id."
  [tags]
  (cond
    (some #(= "epic" (str %)) tags)      (task-kind :task/epic)
    (some #(= "milestone" (str %)) tags) (task-kind :task/milestone)
    :else                                 (task-kind :task/regular)))

(m/=> resolve-task-kind
      [:=> [:cat [:maybe [:or [:sequential :any] [:set :any]]]] TaskKindMalli])

(m/=> classify-move
      [:=> [:cat :string :any [:maybe :map]] MoveEffectMalli])
