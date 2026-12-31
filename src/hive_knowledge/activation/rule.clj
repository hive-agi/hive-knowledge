;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.rule
  "ActivationRule — a condition-to-memory rule as pure DATA.

   A rule says: when the agent is doing X, these memories become eligible to
   ride the next tool response. `:when` is a declarative predicate over the
   activation context; `:then` is a `logic-search/search-goal` spec plus the
   lane and cap that govern its budget.

   OCP: adding a rule is adding a datum to the registry. No dispatcher, no
   condition ns, and no engine code changes.

   The activation context carries the ALLOWLISTED cue tokens only — the ones
   `hive-mcp.channel.task-signal` harvested under `tool-arg-allowlist` minus
   `denied-arg-keys`. A rule therefore cannot read content, code or secrets
   even if it asks: that filter runs upstream, by construction.

   Pure — no IO, deterministic."
  (:require [clojure.set :as set]
            [hive-dsl.adt :as adt :refer [defadt]]
            [hive-knowledge.activation.condition :as cond]
            [malli.core :as m]))

(defadt ActivationRule
  "A condition-to-memory activation rule. One data variant."
  [:rule/active {:id        keyword?   ;; stable identity; also the cooldown key
                 :when      map?       ;; condition over the activation ctx
                 :then      map?       ;; {:goal <search-goal spec> :lane :cap}
                 :cooldown  int?}])    ;; turns before this rule may fire again

(def default-cooldown
  "Turns a rule waits before firing again for the same caller. Activation shapes
   what the agent does, which shapes the cues, which shapes activation — without
   damping the loop locks on."
  20)

(def default-cap
  "Ids one rule may pin per firing."
  3)

(defn rule
  "Build an ActivationRule from a plain map, filling defaults. Total — the
   caller validates separately via `validate`."
  [m]
  (activation-rule :rule/active
                   {:id (:id m)
                    :when (or (:when m) {})
                    :then (or (:then m) {})
                    :cooldown (int (or (:cooldown m) default-cooldown))}))

(defn validate
  "Throw ex-info unless `r` is a well-formed ActivationRule; return it on
   success. Used at the registry boundary."
  [r]
  (adt/validate ActivationRule r))

(defn goal
  "The `logic-search/search-goal` spec a rule activates."
  [r]
  (get-in r [:then :goal] {}))

(defn cap
  "Ids this rule may pin per firing."
  [r]
  (get-in r [:then :cap] default-cap))

(defn lane
  "Lane the rule's ids ride in. :floor pins ahead of the ranker; :pool merely
   contributes tokens."
  [r]
  (get-in r [:then :lane] :floor))

(defn cooldown
  "Turns before this rule may fire again."
  [r]
  (get r :cooldown default-cooldown))

;; =============================================================================
;; :when — the condition, evaluated against an activation context
;; =============================================================================

(def ^:private pred-key
  "Metadata key holding a rule's compiled condition.

   Metadata rather than a field: `ActivationRule` is a `defadt` with a declared
   shape, and a rule must still equal an identical rule that has not been
   through the registry. Metadata carries the compiled form without joining the
   value."
  ::pred)

(defn with-pred
  "`r` carrying its condition compiled, in metadata. Called once by the
   registry; throws on an unknown condition key, which is the point of doing it
   at registration rather than per call."
  [r]
  (vary-meta r assoc pred-key (cond/compile-when (get r :when {}))))

(defn compiled-pred
  "The predicate compiled for `r`, or one compiled now.

   The fallback keeps a rule built outside the registry working, and is what
   makes `matches?` total for a hand-built rule in a test."
  [r]
  (or (get (meta r) pred-key)
      (cond/compile-when (get r :when {}))))

(defn matches?
  "True when `r`'s `:when` condition holds for `ctx`.

   ctx keys read: :tool-name, :cues, :caller-id. Condition keys are an OPEN set
   owned by `activation.condition`; `:tool`, `:cues`, `:cues-all`, `:not-cues`,
   `:caller` and the nesting `:all-of` / `:any-of` / `:none-of` ship today.
   Entries are ANDed and a nil value constrains nothing.

   An empty condition matches every context — deliberately, so a rule that
   should always be eligible needs no special casing. Bound it with :cooldown."
  [r ctx]
  ((compiled-pred r) ctx))

;; =============================================================================
;; Contracts
;; =============================================================================

(def RuleSpec
  "The plain map `rule` builds from. Every key optional: `rule` is total and
   `validate` is where a missing :id is refused."
  [:map
   [:id {:optional true} :any]
   [:when {:optional true} [:maybe :map]]
   [:then {:optional true} [:maybe :map]]
   [:cooldown {:optional true} [:maybe :int]]])

(def Rule
  "A built ActivationRule (the :rule/active variant). :id unchecked."
  [:map
   [:adt/variant [:= :rule/active]]
   [:adt/type [:= :ActivationRule]]
   [:id :any]
   [:when :map]
   [:then :map]
   [:cooldown :int]])

(def ValidRule
  "An ActivationRule that passed `validate`: its :id is a keyword."
  [:map
   [:adt/variant [:= :rule/active]]
   [:adt/type [:= :ActivationRule]]
   [:id :keyword]
   [:when :map]
   [:then :map]
   [:cooldown :int]])

(m/=> rule [:=> [:cat RuleSpec] Rule])
(m/=> validate [:=> [:cat :any] ValidRule])
(m/=> goal [:=> [:cat :map] [:maybe :map]])
(m/=> cap [:=> [:cat :map] :int])
(m/=> lane [:=> [:cat :map] :keyword])
(m/=> cooldown [:=> [:cat :map] :int])
(m/=> with-pred [:=> [:cat :map] :map])
(m/=> compiled-pred [:=> [:cat :map] cond/Pred])
;; ctx may be nil: engine/activate passes the host's ctx through untouched
(m/=> matches? [:=> [:cat :map [:maybe :map]] :boolean])
