;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.conversation-patch.replay
  "U6.1 Conversation-as-Patch — replay / rebase / squash semantics.

   A CONVERSATION is an ordered sequence of TURNS. Each turn carries a
   ConvPatch plus provenance metadata (tool calls, outcome, timestamp).
   Materialized state at any point = `replay` of all turns up to that
   point applied to the initial empty state.

   Three substrate operations:

     replay  [turns]                    → r/ok {:state _ :turns turns}
     rebase  [turns at-id correction]   → r/ok {:turns turns'}
     squash  [turns]                    → r/ok {:state _, :patch combined}

   Pure: no IO, no atoms in the public API.

   Carto Utopic Stack EPIC 20260502003335-3ac8ab9b · Phase 6 · U6.1."
  (:require [hive-dsl.result :as r]
            [hive-knowledge.conversation-patch :as cp]
            [hive-knowledge.conversation-patch.state :as cs]
            [malli.core :as m]))

;; =============================================================================
;; Turn — minimal record over a ConvPatch
;; =============================================================================

(defn make-turn
  "Build a turn map. `turn-id` should be unique within a conversation
   (caller's responsibility — uuid string is fine).

   Required: turn-id, patch.
   Optional: provenance map (defaults to {}), parent-turn-id (defaults nil),
             timestamp (defaults to nil so callers can stamp how they like)."
  [{:keys [turn-id patch parent-turn-id provenance timestamp]
    :or   {provenance {}}}]
  {:turn/id             turn-id
   :turn/parent-turn-id parent-turn-id
   :turn/timestamp      timestamp
   :turn/patch          patch
   :turn/provenance     provenance})

(defn turn?
  "True iff `x` looks like a turn map produced by `make-turn`."
  [x]
  (and (map? x)
       (contains? x :turn/id)
       (contains? x :turn/patch)))

;; =============================================================================
;; Replay — fold patches over the empty state
;; =============================================================================

(defn replay
  "Fold the patches of `turns` over `cs/empty-state` (or a supplied initial
   state) in turn order.

   On success → r/ok {:state state' :turns turns}
   On first apply-patch failure → r/err <category> {:turn-id _ :state-before _ ...}"
  ([turns]
   (replay turns cs/empty-state))
  ([turns init-state]
   (loop [s   init-state
          xs  turns]
     (if (empty? xs)
       (r/ok {:state s :turns turns})
       (let [t   (first xs)
             res (cs/apply-patch s (:turn/patch t))]
         (if (r/ok? res)
           (recur (:state (:ok res)) (rest xs))
           (-> res
               (assoc :turn-id (:turn/id t))
               (assoc :state-before s))))))))

;; =============================================================================
;; Squash — collapse a turn-seq into a single state + a single composite patch
;; =============================================================================

(defn squash
  "Collapse turns into a single materialized state plus a single composite
   ConvPatch (the concatenation of every turn's patch).

   Returns:
     r/ok {:state state' :patch composite-patch :turn-count N}
     r/err — propagates from `replay` if any patch fails."
  [turns]
  (let [replayed (replay turns)]
    (if (r/err? replayed)
      replayed
      (r/ok {:state       (:state (:ok replayed))
             :patch       (apply cp/concat-patch
                                 (mapv :turn/patch turns))
             :turn-count  (count turns)}))))

;; =============================================================================
;; Rebase — substitute / replay onto a corrected base
;; =============================================================================

(defn- find-turn-index
  "Return the 0-based index of the turn with `turn-id`, or nil."
  [turns turn-id]
  (some (fn [[i t]]
          (when (= turn-id (:turn/id t)) i))
        (map-indexed vector turns)))

(defn rebase
  "Rewrite history by *substituting* the patch of the turn identified by
   `at-id` with `correction-patch`, then replaying the trailing turns
   verbatim onto the corrected base.

   Mental model: the LLM realised at turn N+k that turn N produced a
   flawed plan. Rather than appending a fixup turn, the conversation can
   be REWRITTEN so that turn N now carries the corrected patch — and
   later turns rebase onto it. The history is preserved (you still have
   the old turns vector), the rebased conversation is a new value.

   The trailing turns are reused VERBATIM. If a trailing turn references
   a msg-id that no longer exists after the correction (e.g. the
   correction retracted a message a later turn amended), `replay` will
   surface r/err :unknown-msg-id with the offending turn's id.

   Returns:
     r/ok {:turns turns' :state state'}
     r/err :unknown-turn-id {:turn-id at-id} — when at-id not found
     r/err — propagates from replay on a downstream incompatibility."
  [turns at-id correction-patch]
  (if-let [idx (find-turn-index turns at-id)]
    (let [head      (subvec (vec turns) 0 idx)
          target    (nth turns idx)
          tail      (subvec (vec turns) (inc idx))
          corrected (assoc target :turn/patch correction-patch)
          turns'    (into [] (concat head [corrected] tail))
          replayed  (replay turns')]
      (if (r/err? replayed)
        replayed
        (r/ok {:turns turns'
               :state (:state (:ok replayed))})))
    (r/err :unknown-turn-id {:turn-id at-id})))

;; =============================================================================
;; Append (helper for callers building conversations forward)
;; =============================================================================

(defn append-turn
  "Append a turn to a vec of turns, validating that its patch applies
   cleanly to the current replay state. Returns r/ok or r/err.

   This is a *pure* helper — it doesn't touch any store. Use it as the
   logic core of an `IConversationStore` impl."
  [turns turn]
  (let [replayed (replay turns)]
    (if (r/err? replayed)
      replayed
      (let [base   (:state (:ok replayed))
            applied (cs/apply-patch base (:turn/patch turn))]
        (if (r/err? applied)
          (-> applied
              (assoc :turn-id (:turn/id turn))
              (assoc :state-before base))
          (r/ok {:turns (conj (vec turns) turn)
                 :state (:state (:ok applied))}))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def Turn
  "A turn map as `make-turn` builds it. The timestamp is stamped however the
   caller likes, so it is open; generated values stay plain ints."
  [:map
   [:turn/id :string]
   [:turn/parent-turn-id [:maybe :string]]
   [:turn/timestamp [:any {:gen/schema [:maybe :int]}]]
   [:turn/patch cp/Patch]
   [:turn/provenance [:map-of {:gen/max 2 :gen/schema [:map-of {:gen/max 2} :keyword :string]} :any :any]]])

(def ^:private Turns [:sequential {:gen/max 4} Turn])

(def ^:private ReplayErr
  [:map [:error :keyword] [:turn-id :string] [:state-before cs/State]])

(def ReplayResult
  "What `replay` returns: r/ok {:state :turns}, or the first apply-patch
   r/err tagged with the failing turn's id and the state before it."
  [:or [:map [:ok [:map [:state cs/State] [:turns Turns]]]] ReplayErr])

(def SquashResult
  "What `squash` returns: the replayed state, the composite patch and the
   turn count, or the replay error."
  [:or [:map [:ok [:map [:state cs/State] [:patch cp/Patch] [:turn-count nat-int?]]]]
   ReplayErr])

(def RebaseResult
  "What `rebase` returns: the rewritten turns and their state, r/err
   :unknown-turn-id, or the replay error of the rewritten history."
  [:or [:map [:ok [:map [:turns [:vector Turn]] [:state cs/State]]]]
   [:map [:error [:= :unknown-turn-id]] [:turn-id :string]]
   ReplayErr])

(def AppendResult
  "What `append-turn` returns: the extended turns and their state, or an error
   naming the offending turn."
  [:or [:map [:ok [:map [:turns [:vector Turn]] [:state cs/State]]]] ReplayErr])

(m/=> make-turn
      [:=> [:cat [:map
                  [:turn-id :string]
                  [:patch cp/Patch]
                  [:parent-turn-id {:optional true} [:maybe :string]]
                  [:provenance {:optional true}
                   [:map-of {:gen/schema [:map-of {:gen/max 2} :keyword :string]} :any :any]]
                  [:timestamp {:optional true} [:any {:gen/schema [:maybe :int]}]]]]
       Turn])
(m/=> turn? [:=> [:cat :any] :boolean])
(m/=> replay
      [:function
       [:=> [:cat Turns] ReplayResult]
       [:=> [:cat Turns cs/State] ReplayResult]])
(m/=> squash [:=> [:cat Turns] SquashResult])
(m/=> rebase [:=> [:cat Turns :string cp/Patch] RebaseResult])
(m/=> append-turn [:=> [:cat Turns Turn] AppendResult])
