;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.engine
  "Evaluates ActivationRules against one tool call and answers with pinned
   memory ids.

   Two stages, deliberately separated:

     ELIGIBILITY — `resolve-goal` hands the rule's `:then :goal` to
     `activation.resolver`, whose multimethod picks the strategy the goal asked
     for. `:logic` (the default, and what every goal written before the
     multimethod existed gets) runs core.logic goals over a KG-narrowed window
     with negation-as-failure. It returns a SET.

     ORDER — not decided here. The ids become `:pins` on the drain ctx and
     `hive-mcp.channel.drain-rank` ranks and budgets them like everything else.

   Damping, because activation shapes what the agent does, which shapes the
   cues, which shapes activation:
     - per-rule `:cooldown` turns,
     - an id pinned once for a caller is never pinned again that session,
     - `session-pin-cap` bounds total pins per caller.

   Total: every failure path degrades to no pins."
  (:require [hive-knowledge.activation.registry :as reg]
            [hive-knowledge.activation.resolver :as resolver]
            [hive-knowledge.activation.rule :as rule]
            [hive-knowledge.activation.frontier :as frontier]
            [hive-knowledge.activation.spread :as spread]
            [taoensso.timbre :as log]
            [hive-knowledge.activation.telemetry :as telemetry]
            [malli.core :as m]
            [hive-knowledge.activation.condition :as condition]))

(def session-pin-cap
  "Total ids one caller may have pinned across a session."
  60)

(def frontier-goal
  "Spread parameters for the frontier walk.

   Deliberately narrower than a rule's own goal. The frontier answers \"what is
   ONE step from what you just got\", so it stays at depth 1: depth 2 on a graph
   this dense proposes entries whose connection to the task no longer reads as
   a reason, and it costs a second fan-out of edge lookups on a path that runs
   on every tool call."
  {:kind :spread
   :bounds {:depth 1 :seed-cap 6 :per-node-edge-cap 40 :total-edge-cap 200}})

(def frontier-ring-limit
  "Ring entries considered before previewing. Larger than the proposal cap so
   that entries already pinned or already offered are skipped rather than
   silently costing the caller a slot."
  12)

(defonce ^{:doc "Per-caller activation state: {:turn n :fired {rule-id turn}
                 :pinned #{id}}."}
  state
  (atom {}))

(defn reset-state!
  "Forget every caller's turn counter, cooldowns and pin history. For testing
   and for starting a fresh session."
  []
  (reset! state {})
  nil)

;; =============================================================================
;; Eligibility — the set, decided by core.logic
;; =============================================================================

(defn resolve-goal
  "Eligible ids for `goal`, capped at `limit`.

   Delegates to `resolver/resolve-ids`, which dispatches on the goal's `:kind`.
   The engine is the place cooldowns and pin history are decided; WHICH ids a
   goal denotes is the resolver's question, and adding a way to answer it is a
   `defmethod` there rather than a branch here."
  [goal limit]
  (resolver/resolve-ids goal limit))

;; =============================================================================
;; Damping — cooldown, no-repeat, session cap
;; =============================================================================

(defn- cooled-down?
  "True when `r` has not fired for this caller within its cooldown window."
  [{:keys [turn fired]} r]
  (let [last-fired (get fired (:id r))]
    (or (nil? last-fired)
        (>= (- turn last-fired) (rule/cooldown r)))))

(defn eligible-rules
  "Registered rules whose `:when` matches `ctx` and whose cooldown has elapsed
   for this caller."
  [caller-state ctx]
  (filterv (fn [r] (and (rule/matches? r ctx) (cooled-down? caller-state r)))
           (reg/rules)))

;; =============================================================================
;; The provider answer
;; =============================================================================

(defn frontier-for
  "Proposals for the ring just outside `seeds`, minus what this caller already
   holds or has been offered. [] on any failure.

   Seeded from every id the firing rules RESOLVED, not from the subset that
   became pins. An id already pinned earlier in the session is exactly the
   right place to spread from: the agent has it, so what is worth offering is
   its neighbourhood. Seeding from pins alone would silence the frontier for
   the whole length of a cooldown, which is most of a session."
  [seeds caller-state]
  (try
    (if (empty? seeds)
      []
      (frontier/propose (spread/ring seeds frontier-goal frontier-ring-limit)
                        {:pinned (:pinned caller-state)
                         :offered (:offered caller-state)}))
    (catch Throwable t
      (log/debug t "activation: frontier failed; pins ride alone")
      [])))

(defn activate
  "Pins and proposals for one tool call.

   Returns `{:pins #{id} :frontier [{:id :T :title :via}]}`, either key absent
   when empty, or `{}` when nothing fires. Advances the caller's turn counter,
   stamps every rule that MATCHED — whether or not it produced ids, so a rule
   with a dry goal cannot re-query the store every turn — and records both the
   pins and the offers so neither is pushed twice in a session.

   Pins carry BODIES and are therefore capped by `session-pin-cap`; proposals
   carry a headline each, so they are bounded per call rather than per session.

   Every offer is also folded into `activation.telemetry`, which is where the
   question that matters (was an offered id ever FETCHED) gets answered. That
   fold is in-memory and cannot fail the activation.

   `ctx` is the read-only view from `hive-mcp.channel.activation`:
   {:tool-name :cues :caller-id}."
  [{:keys [caller-id] :as ctx}]
  (let [key (or caller-id "coordinator")
        cs (update (get @state key {:turn 0 :fired {} :pinned #{} :offered #{}})
                   :turn inc)
        firing (eligible-rules cs ctx)
        resolved (into []
                       (comp (mapcat (fn [r] (resolve-goal (rule/goal r) (rule/cap r))))
                             (distinct))
                       firing)
        room (max 0 (- session-pin-cap (count (:pinned cs))))
        pins (when (pos? room)
               (into [] (comp (remove (:pinned cs)) (take room)) resolved))
        proposals (frontier-for resolved cs)
        fired-ids (mapv :id firing)]
    (when (seq proposals)
      (try
        (telemetry/record-offers! key (:turn cs) proposals)
        (catch Throwable t
          (log/debug t "activation: telemetry fold failed; offers still ride"))))
    (swap! state assoc key
           (-> cs
               (update :fired into (zipmap fired-ids (repeat (:turn cs))))
               (update :pinned into pins)
               (update :offered into (map :id) proposals)))
    (cond-> {}
      (seq pins) (assoc :pins (set pins))
      (seq proposals) (assoc :frontier proposals))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def CallerState
  "One caller's damping state. Every key optional: a fresh caller has none."
  [:map
   [:turn {:optional true} :int]
   [:fired {:optional true} [:map-of :keyword :int]]
   [:pinned {:optional true} [:set :any]]
   [:offered {:optional true} [:set :any]]])

(def Answer
  "The provider answer: pins and proposals, each key absent when empty."
  [:map
   [:pins {:optional true} [:set :any]]
   [:frontier {:optional true} [:vector frontier/Proposal]]])

(m/=> reset-state! [:=> [:cat] :nil])
(m/=> resolve-goal [:=> [:cat resolver/Goal :int] [:sequential :any]])
(m/=> eligible-rules [:=> [:cat CallerState [:maybe condition/Ctx]] [:vector rule/Rule]])
(m/=> frontier-for [:=> [:cat [:sequential :any] CallerState] [:vector frontier/Proposal]])
;; nil ctx is accepted: addon/provider forwards whatever the host hands it,
;; and a nil ctx resolves to the "coordinator" caller
(m/=> activate [:=> [:cat [:maybe condition/Ctx]] Answer])
