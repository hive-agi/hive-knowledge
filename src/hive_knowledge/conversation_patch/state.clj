;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch.state
  "U6.1 — ConvState materialization.

   A ConvState is the pure DATA snapshot a `ConvPatch` operates on:

     {:msgs   {msg-id -> {:role _ :content _ :parent _ :annotations _}}
      :order  [msg-id ...]   ;; insertion order (stable across replays)
      :head   msg-id-or-nil} ;; last-added or last-touched msg

   `apply-patch` is the *only* way ConvState advances. It returns a Result
   so referential errors (retracting a missing msg-id, double-adding,
   replacing what isn't there) surface as data instead of exceptions.

   Pure: no IO, no atoms.

   Carto Utopic Stack EPIC 20260502003335-3ac8ab9b · Phase 6 · U6.1."
  (:require [hive-dsl.adt :refer [adt-case]]
            [hive-dsl.result :as r]
            [hive-knowledge.conversation-patch :as cp]
            [malli.core :as m]))

;; =============================================================================
;; Empty / construction
;; =============================================================================

(def empty-state
  "The initial empty conversation state."
  {:msgs {} :order [] :head nil})

(defn make-state
  "Build a state from a map literal (mostly for tests). Validates :order
   ⊆ keys(:msgs) but does not require :head to be present."
  [{:keys [msgs order head] :or {msgs {} order [] head nil}}]
  {:msgs  (or msgs {})
   :order (vec (or order []))
   :head  head})

;; =============================================================================
;; Single-op application
;; =============================================================================

(defn- apply-add-msg
  [state op]
  (let [{:keys [msg-id role content parent]} op]
    (cond
      (contains? (:msgs state) msg-id)
      (r/err :duplicate-msg-id {:msg-id msg-id})

      (and parent (not (contains? (:msgs state) parent)))
      (r/err :unknown-parent {:msg-id msg-id :parent parent})

      :else
      (r/ok (-> state
                (assoc-in [:msgs msg-id]
                          {:role role
                           :content content
                           :parent parent
                           :annotations {}})
                (update :order conj msg-id)
                (assoc :head msg-id))))))

(defn- apply-retract-msg
  [state op]
  (let [{:keys [msg-id]} op]
    (if-not (contains? (:msgs state) msg-id)
      (r/err :unknown-msg-id {:msg-id msg-id :op :retract})
      (let [order'  (filterv #(not= % msg-id) (:order state))
            msgs'   (dissoc (:msgs state) msg-id)
            head'   (cond
                      (not= (:head state) msg-id) (:head state)
                      (seq order')                (peek order')
                      :else                       nil)]
        (r/ok (assoc state
                     :msgs msgs'
                     :order order'
                     :head head'))))))

(defn- apply-replace-msg
  [state op]
  (let [{:keys [msg-id new-content]} op]
    (if-not (contains? (:msgs state) msg-id)
      (r/err :unknown-msg-id {:msg-id msg-id :op :replace})
      (r/ok (assoc-in state [:msgs msg-id :content] new-content)))))

(defn- apply-amend-msg
  [state op]
  (let [{:keys [msg-id]} op
        merge-map (:merge op)]
    (cond
      (not (contains? (:msgs state) msg-id))
      (r/err :unknown-msg-id {:msg-id msg-id :op :amend})

      (not (map? merge-map))
      (r/err :bad-merge-payload {:msg-id msg-id})

      :else
      (let [existing (get-in state [:msgs msg-id :content])]
        (cond
          (map? existing)
          (r/ok (update-in state [:msgs msg-id :content]
                           merge merge-map))

          (nil? existing)
          (r/ok (assoc-in state [:msgs msg-id :content] merge-map))

          :else
          (r/err :amend-incompatible
                 {:msg-id msg-id
                  :detail "amend-msg requires existing content to be a map or nil"}))))))

(defn- apply-annotate
  [state op]
  (let [{:keys [msg-id annotations]} op]
    (cond
      (not (contains? (:msgs state) msg-id))
      (r/err :unknown-msg-id {:msg-id msg-id :op :annotate})

      (not (map? annotations))
      (r/err :bad-annotations {:msg-id msg-id})

      :else
      (r/ok (update-in state [:msgs msg-id :annotations]
                       merge annotations)))))

(defn apply-op
  "Apply a single atomic op (no concat/empty) to `state`.
   Returns r/ok {:state state'} or r/err category data."
  [state op]
  (let [result (adt-case cp/ConvPatch op
                 :conv-patch/add-msg     (apply-add-msg state op)
                 :conv-patch/retract-msg (apply-retract-msg state op)
                 :conv-patch/replace-msg (apply-replace-msg state op)
                 :conv-patch/amend-msg   (apply-amend-msg state op)
                 :conv-patch/annotate    (apply-annotate state op)
                 :conv-patch/concat      (r/err :non-atomic-op
                                                {:variant :conv-patch/concat})
                 :conv-patch/empty       (r/err :non-atomic-op
                                                {:variant :conv-patch/empty}))]
    (if (r/ok? result)
      (r/ok {:state (:ok result)})
      result)))

;; =============================================================================
;; Whole-patch application (folds atomic ops over the state)
;; =============================================================================

(defn apply-patch
  "Apply a ConvPatch to a state. Folds left over `flatten-patch`. The first
   error short-circuits and is returned with the partial state up to that
   point under :state-before.

   Returns:
     r/ok  {:state state'}
     r/err <category> {:msg-id _, :state-before state-at-failure, :op op}"
  [state patch]
  (let [ops (cp/flatten-patch patch)]
    (loop [s   state
           xs  ops]
      (if (empty? xs)
        (r/ok {:state s})
        (let [op  (first xs)
              res (apply-op s op)]
          (if (r/ok? res)
            (recur (:state (:ok res)) (rest xs))
            (-> res
                (assoc :state-before s)
                (assoc :op op))))))))

;; =============================================================================
;; Convenience accessors
;; =============================================================================

(defn messages-in-order
  "Return the messages of a state in insertion order. Each element is
   `(get (:msgs state) id)` augmented with :msg-id."
  [state]
  (mapv (fn [id]
          (assoc (get-in state [:msgs id]) :msg-id id))
        (:order state)))

(defn message
  "Look up a single message by id, or nil. Includes :msg-id in the return
   so callers can use it standalone."
  [state msg-id]
  (when-let [m (get-in state [:msgs msg-id])]
    (assoc m :msg-id msg-id)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private Payload
  [:any {:gen/schema [:or :string :keyword :int]}])

(def Msg
  "One materialized message inside a ConvState. `:parent` is whatever the
   add-msg op carried once it resolved (nil, or a known msg-id)."
  [:map
   [:role Payload]
   [:content Payload]
   [:parent [:any {:gen/schema [:maybe cp/MsgId]}]]
   [:annotations [:map-of {:gen/max 2} :any :any]]])

(def State
  "A ConvState snapshot: messages by id, insertion order and head."
  [:map
   [:msgs [:map-of {:gen/max 3} cp/MsgId Msg]]
   [:order [:vector cp/MsgId]]
   [:head [:maybe cp/MsgId]]])

(def ^:private StateErr
  [:map [:error [:enum :duplicate-msg-id :unknown-parent :unknown-msg-id
                 :bad-merge-payload :amend-incompatible :bad-annotations
                 :non-atomic-op]]])

(def ^:private PatchErr
  [:map
   [:error [:enum :duplicate-msg-id :unknown-parent :unknown-msg-id
            :bad-merge-payload :amend-incompatible :bad-annotations]]
   [:state-before State]
   [:op cp/AtomicOp]])

(def ApplyOpResult
  "What `apply-op` returns: r/ok {:state} or r/err with its category."
  [:or [:map [:ok [:map [:state State]]]] StateErr])

(def ApplyPatchResult
  "What `apply-patch` returns: r/ok {:state} or the first r/err, carrying the
   state at failure and the failing op."
  [:or [:map [:ok [:map [:state State]]]] PatchErr])

(m/=> make-state
      [:=> [:cat [:map
                  [:msgs {:optional true} [:maybe [:map-of {:gen/max 3} cp/MsgId Msg]]]
                  [:order {:optional true} [:maybe [:sequential cp/MsgId]]]
                  [:head {:optional true} [:maybe cp/MsgId]]]]
       State])
(m/=> apply-op [:=> [:cat State cp/Patch] ApplyOpResult])
(m/=> apply-patch [:=> [:cat State cp/Patch] ApplyPatchResult])
(m/=> messages-in-order [:=> [:cat State] [:vector :map]])
(m/=> message [:=> [:cat State :any] [:maybe [:map [:msg-id :any]]]])
