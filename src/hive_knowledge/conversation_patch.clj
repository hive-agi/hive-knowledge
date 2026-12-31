;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch
  "U6.1 Conversation-as-Patch — ConvPatch ADT.

   A conversation is modeled as a sequence of TURNS. Each turn carries a
   PATCH that mutates the conversation state. Patches are immutable data
   (ADT variants), composable as a monoid (concat/empty), and form the
   substrate for replay / rebase / squash semantics.

   Architectural twin of `hive-carto.carto-editing.patch` (CartoPatch
   over code AST). Both expose the same algebraic shape — monoid
   composition, op-anchor addressing, simplify / canonicalize / commute? /
   conflicts / merge / subsumes? / invert — but ConvPatch operates on
   MESSAGE state instead of source code.

   Op vocabulary:
     :conv-patch/add-msg     — append a new message
     :conv-patch/retract-msg — remove a message by id
     :conv-patch/replace-msg — overwrite content of an existing message
     :conv-patch/amend-msg   — merge partial content map into a message
     :conv-patch/annotate    — attach sidecar metadata to a message
     :conv-patch/concat      — composite (monoid op)
     :conv-patch/empty       — identity

   Pure DATA. No IO, no atoms, no protocols in this namespace.

   Carto Utopic Stack EPIC 20260502003335-3ac8ab9b · Phase 6 · U6.1."
  (:require [hive-dsl.adt :refer [defadt adt-case]]
            [malli.core :as m]))

;; =============================================================================
;; ConvPatch ADT
;; =============================================================================

(defadt ConvPatch
  "Closed sum of atomic conversation operations.
   Composable via concat-patch (monoid)."
  [:conv-patch/add-msg     {:msg-id string? :role any? :content any? :parent any?}]
  [:conv-patch/retract-msg {:msg-id string?}]
  [:conv-patch/replace-msg {:msg-id string? :new-content any?}]
  [:conv-patch/amend-msg   {:msg-id string? :merge map?}]
  [:conv-patch/annotate    {:msg-id string? :annotations map?}]
  [:conv-patch/concat      {:patches vector?}]
  [:conv-patch/empty       {}])

;; =============================================================================
;; Constructors
;; =============================================================================

(def empty-patch
  "Monoid identity — no operations."
  (conv-patch :conv-patch/empty))

(defn add-msg
  "Constructor for an :conv-patch/add-msg op.
   `parent` may be nil for a root message."
  ([msg-id role content]
   (add-msg msg-id role content nil))
  ([msg-id role content parent]
   (conv-patch :conv-patch/add-msg
               {:msg-id msg-id :role role :content content :parent parent})))

(defn retract-msg
  "Constructor for an :conv-patch/retract-msg op."
  [msg-id]
  (conv-patch :conv-patch/retract-msg {:msg-id msg-id}))

(defn replace-msg
  "Constructor for an :conv-patch/replace-msg op."
  [msg-id new-content]
  (conv-patch :conv-patch/replace-msg
              {:msg-id msg-id :new-content new-content}))

(defn amend-msg
  "Constructor for an :conv-patch/amend-msg op. `merge-map` is partial-merged
   into the existing message content (map merge semantics)."
  [msg-id merge-map]
  (conv-patch :conv-patch/amend-msg
              {:msg-id msg-id :merge merge-map}))

(defn annotate
  "Constructor for an :conv-patch/annotate op. Annotations are sidecar
   metadata — they don't mutate :content."
  [msg-id annotations]
  (conv-patch :conv-patch/annotate
              {:msg-id msg-id :annotations annotations}))

;; =============================================================================
;; Composition (monoid)
;; =============================================================================

(defn concat-patch
  "Combine patches into a single compound patch.
   Flattens nested concats and skips empties.
   Associative; identity is `empty-patch`."
  [& patches]
  (let [non-empty (into []
                        (comp (filter some?)
                              (remove #(= :conv-patch/empty (:adt/variant %))))
                        patches)]
    (case (count non-empty)
      0 empty-patch
      1 (first non-empty)
      (conv-patch :conv-patch/concat {:patches non-empty}))))

;; =============================================================================
;; Flattening
;; =============================================================================

(defn flatten-patch
  "Concat tree → flat vec of atomic ops.
   No :conv-patch/concat or :conv-patch/empty in result. Preserves order."
  [patch]
  (adt-case ConvPatch patch
    :conv-patch/empty       []
    :conv-patch/concat      (into [] (mapcat flatten-patch) (:patches patch))
    :conv-patch/add-msg     [patch]
    :conv-patch/retract-msg [patch]
    :conv-patch/replace-msg [patch]
    :conv-patch/amend-msg   [patch]
    :conv-patch/annotate    [patch]))

;; =============================================================================
;; Query helpers
;; =============================================================================

(defn op-msg-id
  "Extract the target msg-id from an atomic op. Returns nil for
   :conv-patch/concat / :conv-patch/empty."
  [op]
  (adt-case ConvPatch op
    :conv-patch/add-msg     (:msg-id op)
    :conv-patch/retract-msg (:msg-id op)
    :conv-patch/replace-msg (:msg-id op)
    :conv-patch/amend-msg   (:msg-id op)
    :conv-patch/annotate    (:msg-id op)
    :conv-patch/concat      nil
    :conv-patch/empty       nil))

(defn touched-msg-ids
  "Set of all msg-ids touched by a patch (any op type)."
  [patch]
  (into #{}
        (keep op-msg-id)
        (flatten-patch patch)))

;; =============================================================================
;; Contracts
;; =============================================================================
;;
;; Malli mirror of the ConvPatch ADT above: the defadt field predicates
;; (string? / map? / vector? / any?) transcribed variant by variant. Payload
;; slots the ADT types as any? stay :any in the contract; their :gen/schema only
;; keeps generated values plain EDN so goldens stay canonical.

(def MsgId
  "Conversation message id (the ADT's string? slot)."
  :string)

(def ^:private Payload
  [:any {:gen/schema [:or :string :keyword :int]}])

(def ^:private PayloadMap
  [:map-of {:gen/schema [:map-of {:gen/max 3} :keyword :string]} :any :any])

(defn- variant [v & entries]
  (into [:map [:adt/variant [:= v]] [:adt/type [:= :ConvPatch]]] entries))

(def AtomicOp
  "One atomic (non-composite) ConvPatch op."
  [:multi {:dispatch :adt/variant}
   [:conv-patch/add-msg
    (variant :conv-patch/add-msg [:msg-id MsgId] [:role Payload] [:content Payload] [:parent Payload])]
   [:conv-patch/retract-msg (variant :conv-patch/retract-msg [:msg-id MsgId])]
   [:conv-patch/replace-msg (variant :conv-patch/replace-msg [:msg-id MsgId] [:new-content Payload])]
   [:conv-patch/amend-msg (variant :conv-patch/amend-msg [:msg-id MsgId] [:merge PayloadMap])]
   [:conv-patch/annotate (variant :conv-patch/annotate [:msg-id MsgId] [:annotations PayloadMap])]])

(def Patch
  "Any ConvPatch: an atomic op, the empty identity, or a (nested) concat."
  [:schema {:registry {::patch [:or AtomicOp
                                (variant :conv-patch/empty)
                                (variant :conv-patch/concat
                                         [:patches [:vector {:gen/max 3} [:ref ::patch]]])]}}
   [:ref ::patch]])

(m/=> add-msg [:function
               [:=> [:cat MsgId Payload Payload] AtomicOp]
               [:=> [:cat MsgId Payload Payload Payload] AtomicOp]])
(m/=> retract-msg [:=> [:cat MsgId] AtomicOp])
(m/=> replace-msg [:=> [:cat MsgId Payload] AtomicOp])
(m/=> amend-msg [:=> [:cat MsgId PayloadMap] AtomicOp])
(m/=> annotate [:=> [:cat MsgId PayloadMap] AtomicOp])
(m/=> concat-patch [:=> [:cat [:* [:maybe Patch]]] Patch])
(m/=> flatten-patch [:=> [:cat Patch] [:vector AtomicOp]])
(m/=> op-msg-id [:=> [:cat Patch] [:maybe MsgId]])
(m/=> touched-msg-ids [:=> [:cat Patch] [:set MsgId]])
