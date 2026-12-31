;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch.algebra
  "U6.1 Conversation-as-Patch — algebra layer over the ConvPatch monoid.

   Architectural twin of `hive-carto.carto-editing.patch-algebra`. Same
   shape (op-anchor, simplify, canonicalize, equiv?, commute?, conflicts,
   merge-patches, project-by-msg, group-by-msg, subsumes?, invert-syntactic)
   but operating on conversation operations instead of code refactors.

   PURE — no IO, no atoms in the public API.

   Carto Utopic Stack EPIC 20260502003335-3ac8ab9b · Phase 6 · U6.1."
  (:require [clojure.set :as set]
            [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-knowledge.conversation-patch :as cp]
            [malli.core :as m]))

;; =============================================================================
;; Anchoring — addressing key per atomic op
;; =============================================================================

(defn op-anchor
  "Return the addressing key for a single atomic ConvPatch op. Two ops
   with the same anchor target the same logical message — anchors drive
   `commute?` and `conflicts`.

   Returns nil for :conv-patch/concat / :conv-patch/empty.

   Shape: {:variant <kw> :msg-id <str>}"
  [op]
  (adt-case cp/ConvPatch op
    :conv-patch/add-msg     {:variant :add-msg     :msg-id (:msg-id op)}
    :conv-patch/retract-msg {:variant :retract-msg :msg-id (:msg-id op)}
    :conv-patch/replace-msg {:variant :replace-msg :msg-id (:msg-id op)}
    :conv-patch/amend-msg   {:variant :amend-msg   :msg-id (:msg-id op)}
    :conv-patch/annotate    {:variant :annotate    :msg-id (:msg-id op)}
    :conv-patch/concat      nil
    :conv-patch/empty       nil))

(defn- anchor-key
  "Canonical sort key derived from an op's anchor. Stable string tuple."
  [op]
  (let [a (op-anchor op)]
    [(or (:msg-id a) "")
     (str (:variant a))]))

;; =============================================================================
;; Simplify — drop noise within a patch
;; =============================================================================

(defn- last-replace-indexes
  "For each msg-id with multiple :conv-patch/replace-msg ops, mark every
   index except the LAST. Later writes shadow earlier writes."
  [indexed]
  (let [last-by-id (reduce
                    (fn [acc [i op]]
                      (if (= :conv-patch/replace-msg (:adt/variant op))
                        (assoc acc (:msg-id op) i)
                        acc))
                    {}
                    indexed)
        keep-set   (set (vals last-by-id))]
    (->> indexed
         (filter (fn [[_ op]]
                   (= :conv-patch/replace-msg (:adt/variant op))))
         (map first)
         (remove keep-set)
         set)))

(defn- add-retract-pair-drop-indexes
  "If add-msg and retract-msg for the same msg-id appear in any order
   without an intervening op on that id, mark BOTH for drop. Each op
   participates in at most one cancellation."
  [indexed]
  (let [tagged (filter (fn [[_ op]]
                         (#{:conv-patch/add-msg :conv-patch/retract-msg}
                          (:adt/variant op)))
                       indexed)]
    (loop [remaining tagged
           consumed  #{}]
      (if (empty? remaining)
        consumed
        (let [[i op] (first remaining)]
          (if (contains? consumed i)
            (recur (rest remaining) consumed)
            (let [partner (some
                           (fn [[j op']]
                             (when (and (not= i j)
                                        (not (contains? consumed j))
                                        (= (:msg-id op) (:msg-id op'))
                                        (not= (:adt/variant op)
                                              (:adt/variant op')))
                               j))
                           (rest remaining))]
              (if partner
                (recur (rest remaining) (conj consumed i partner))
                (recur (rest remaining) consumed)))))))))

(defn simplify
  "Cancel inverse-pair ops in `patch`. Pure; returns a new ConvPatch.

   Cancellation rules:
     1. :conv-patch/add-msg + :conv-patch/retract-msg (any order) on the
        same msg-id → both dropped.
     2. Multiple :conv-patch/replace-msg on the same msg-id → keep only
        the LAST.

   :conv-patch/amend-msg and :conv-patch/annotate pass through untouched
   — they're additive-merge ops and the runtime semantics already handle
   accumulation."
  [patch-in]
  (let [flat     (cp/flatten-patch patch-in)
        indexed  (vec (map-indexed vector flat))
        drop-rep (last-replace-indexes indexed)
        drop-pair (add-retract-pair-drop-indexes indexed)
        drop-set (set/union drop-rep drop-pair)
        kept     (->> indexed
                      (remove (fn [[i _]] (contains? drop-set i)))
                      (mapv second))]
    (when (seq drop-set)
      (log/debug "conv-patch/simplify: dropped" (count drop-set) "of"
                 (count flat) "ops"))
    (apply cp/concat-patch kept)))

;; =============================================================================
;; Canonical form
;; =============================================================================

(defn canonicalize
  "Return a canonical form of `patch`: flatten, sort by anchor key,
   simplify. Idempotent."
  [patch-in]
  (let [flat   (cp/flatten-patch patch-in)
        sorted (vec (sort-by anchor-key flat))]
    (simplify (apply cp/concat-patch sorted))))

;; =============================================================================
;; Equivalence
;; =============================================================================

(defn equiv?
  "True iff `a` and `b` flatten to the same op sequence after canonicalize.
   Stronger than `=` because it ignores op order on disjoint targets and
   inverse-pair / shadowed-replace noise."
  [a b]
  (= (cp/flatten-patch (canonicalize a))
     (cp/flatten-patch (canonicalize b))))

;; =============================================================================
;; Commutativity
;; =============================================================================

(defn commute?
  "True iff `a` and `b` touch disjoint message ids — same-message ops are
   ordering-sensitive."
  [a b]
  (empty? (set/intersection (cp/touched-msg-ids a)
                            (cp/touched-msg-ids b))))

;; =============================================================================
;; Conflict detection
;; =============================================================================

(defn- conflict-replace-replace
  [a-op b-op]
  (when (and (= :conv-patch/replace-msg (:adt/variant a-op))
             (= :conv-patch/replace-msg (:adt/variant b-op))
             (= (:msg-id a-op) (:msg-id b-op))
             (not= (:new-content a-op) (:new-content b-op)))
    {:type   :replace-replace
     :a-op   a-op
     :b-op   b-op
     :detail (str "Both patches replace " (:msg-id a-op)
                  " with different content")
     :anchor {:msg-id (:msg-id a-op)}}))

(defn- conflict-retract-then-mutate
  [a-op b-op]
  (when (and (= :conv-patch/retract-msg (:adt/variant a-op))
             (#{:conv-patch/replace-msg :conv-patch/amend-msg
                :conv-patch/annotate} (:adt/variant b-op))
             (= (:msg-id a-op) (:msg-id b-op)))
    {:type   :retract-then-mutate
     :a-op   a-op
     :b-op   b-op
     :detail (str "Patch a retracts " (:msg-id a-op)
                  " but patch b mutates the same msg")
     :anchor {:msg-id (:msg-id a-op)}}))

(defn- conflict-mutate-then-retract
  [a-op b-op]
  (when (and (#{:conv-patch/replace-msg :conv-patch/amend-msg
                :conv-patch/annotate} (:adt/variant a-op))
             (= :conv-patch/retract-msg (:adt/variant b-op))
             (= (:msg-id a-op) (:msg-id b-op)))
    {:type   :mutate-then-retract
     :a-op   a-op
     :b-op   b-op
     :detail (str "Patch a mutates " (:msg-id a-op)
                  " but patch b retracts the same msg")
     :anchor {:msg-id (:msg-id a-op)}}))

(defn- conflict-add-add
  [a-op b-op]
  (when (and (= :conv-patch/add-msg (:adt/variant a-op))
             (= :conv-patch/add-msg (:adt/variant b-op))
             (= (:msg-id a-op) (:msg-id b-op)))
    {:type   :add-add-collision
     :a-op   a-op
     :b-op   b-op
     :detail (str "Both patches add a message with id " (:msg-id a-op))
     :anchor {:msg-id (:msg-id a-op)}}))

(def ^:private conflict-detectors
  [conflict-replace-replace
   conflict-retract-then-mutate
   conflict-mutate-then-retract
   conflict-add-add])

(defn conflicts
  "Detect cross-patch conflicts. Walk (flatten-patch a) × (flatten-patch b)
   and emit one record per detector hit. Returns an empty vec when none
   fire.

   Conflict shape:
     {:type    :replace-replace
              | :retract-then-mutate
              | :mutate-then-retract
              | :add-add-collision
      :a-op   <ConvPatch op from a>
      :b-op   <ConvPatch op from b>
      :detail \"human-readable summary\"
      :anchor {:msg-id <str>}}"
  [a b]
  (let [as (cp/flatten-patch a)
        bs (cp/flatten-patch b)]
    (vec
     (for [a-op as
           b-op bs
           detector conflict-detectors
           :let [hit (detector a-op b-op)]
           :when hit]
       hit))))

;; =============================================================================
;; Merge — compose with conflict check
;; =============================================================================

(defn merge-patches
  "Compose `a` and `b` via concat-patch IFF they don't conflict.

   On success → r/ok {:patch (canonicalize merged)}
   On conflict → r/err :conflict {:conflicts cs}"
  [a b]
  (let [cs (conflicts a b)]
    (if (empty? cs)
      (r/ok {:patch (canonicalize (cp/concat-patch a b))})
      (r/err :conflict {:conflicts cs}))))

;; =============================================================================
;; Projection / grouping by msg-id
;; =============================================================================

(defn project-by-msg
  "Return a ConvPatch containing only ops whose anchor `:msg-id` is in
   `msg-id-set`."
  [patch-in msg-id-set]
  (let [ids   (set msg-id-set)
        flat  (cp/flatten-patch patch-in)
        kept  (filterv (fn [op]
                         (when-let [id (:msg-id (op-anchor op))]
                           (contains? ids id)))
                       flat)]
    (apply cp/concat-patch kept)))

(defn group-by-msg
  "Split `patch` into `{msg-id-or-::no-msg → ConvPatch}`. Each bucket built
   via concat-patch."
  [patch-in]
  (let [flat (cp/flatten-patch patch-in)
        by   (group-by (fn [op]
                         (or (:msg-id (op-anchor op)) ::no-msg))
                       flat)]
    (into {}
          (map (fn [[k ops]] [k (apply cp/concat-patch ops)]))
          by)))

;; =============================================================================
;; Subsumption
;; =============================================================================

(defn subsumes?
  "True iff every flat op in (canonicalize b) already appears in
   (canonicalize a)."
  [a b]
  (set/subset? (set (cp/flatten-patch (canonicalize b)))
               (set (cp/flatten-patch (canonicalize a)))))

;; =============================================================================
;; Syntactic inverse
;; =============================================================================

(declare invert-syntactic)

(defn- invert-children
  "Invert each child patch, REVERSE order, fold into a single result.
   Errors collect their `:ops` payload."
  [patches]
  (let [results (mapv invert-syntactic patches)
        errs    (filterv r/err? results)]
    (if (seq errs)
      (r/err :needs-old-state
             {:ops (vec (mapcat :ops errs))})
      (r/ok {:patch (apply cp/concat-patch
                           (reverse (mapv #(:patch (:ok %)) results)))}))))

(defn invert-syntactic
  "Algebraic syntactic inverse of `patch`. Returns r/ok / r/err.

   Well-defined cases:
     - :conv-patch/empty       → empty-patch
     - :conv-patch/concat      → invert children, reverse, concat
     - :conv-patch/add-msg     → :conv-patch/retract-msg same msg-id

   Pre-state-needing cases (return r/err :needs-old-state):
     - :conv-patch/retract-msg — need original :role / :content / :parent
                                  to re-add
     - :conv-patch/replace-msg — need pre-content to restore
     - :conv-patch/amend-msg   — partial merge over unknown prior content
     - :conv-patch/annotate    — annotation merge is non-invertible without
                                  the prior annotations map"
  [patch-in]
  (adt-case cp/ConvPatch patch-in
    :conv-patch/empty
    (r/ok {:patch cp/empty-patch})

    :conv-patch/concat
    (invert-children (:patches patch-in))

    :conv-patch/add-msg
    (r/ok {:patch (cp/retract-msg (:msg-id patch-in))})

    :conv-patch/retract-msg
    (r/err :needs-old-state {:ops [patch-in]})

    :conv-patch/replace-msg
    (r/err :needs-old-state {:ops [patch-in]})

    :conv-patch/amend-msg
    (r/err :needs-old-state {:ops [patch-in]})

    :conv-patch/annotate
    (r/err :needs-old-state {:ops [patch-in]})))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Anchor
  "The addressing key `op-anchor` returns for an atomic op."
  [:map
   [:variant [:enum :add-msg :retract-msg :replace-msg :amend-msg :annotate]]
   [:msg-id cp/MsgId]])

(def Conflict
  "One cross-patch conflict record, as `conflicts` documents it."
  [:map
   [:type [:enum :replace-replace :retract-then-mutate
           :mutate-then-retract :add-add-collision]]
   [:a-op cp/AtomicOp]
   [:b-op cp/AtomicOp]
   [:detail :string]
   [:anchor [:map [:msg-id cp/MsgId]]]])

(def ^:private PatchOk
  [:map [:ok [:map [:patch cp/Patch]]]])

(def MergeResult
  "What `merge-patches` returns: r/ok with the canonical merge, or r/err
   :conflict with every conflict found."
  [:or PatchOk
   [:map [:error [:= :conflict]] [:conflicts [:vector {:min 1} Conflict]]]])

(def InvertResult
  "What `invert-syntactic` returns: r/ok with the inverse patch, or r/err
   :needs-old-state with the ops that cannot be inverted without prior state."
  [:or PatchOk
   [:map [:error [:= :needs-old-state]] [:ops [:vector {:min 1} cp/AtomicOp]]]])

(m/=> op-anchor [:=> [:cat cp/Patch] [:maybe Anchor]])
(m/=> simplify [:=> [:cat cp/Patch] cp/Patch])
(m/=> canonicalize [:=> [:cat cp/Patch] cp/Patch])
(m/=> equiv? [:=> [:cat cp/Patch cp/Patch] :boolean])
(m/=> commute? [:=> [:cat cp/Patch cp/Patch] :boolean])
(m/=> conflicts [:=> [:cat cp/Patch cp/Patch] [:vector Conflict]])
(m/=> merge-patches [:=> [:cat cp/Patch cp/Patch] MergeResult])
(m/=> project-by-msg
      [:=> [:cat cp/Patch [:or [:set cp/MsgId] [:sequential cp/MsgId]]] cp/Patch])
(m/=> group-by-msg
      [:=> [:cat cp/Patch] [:map-of [:or cp/MsgId [:= ::no-msg]] cp/Patch]])
(m/=> subsumes? [:=> [:cat cp/Patch cp/Patch] :boolean])
(m/=> invert-syntactic [:=> [:cat cp/Patch] InvertResult])
