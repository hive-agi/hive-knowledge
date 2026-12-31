;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.registry
  "OCP registry of ActivationRules, keyed by :id.

   A new activation is a `register!` of a datum. The engine iterates whatever
   is here; it never learns rule names. Last write wins per :id, so a REPL
   re-register replaces rather than duplicates."
  (:require [hive-knowledge.activation.rule :as rule]
            [malli.core :as m]))

(defonce ^{:doc "Map of rule :id -> ActivationRule."}
  registry
  (atom {}))

(defn register!
  "Validate, COMPILE and install `r` (an ActivationRule or a plain rule map).

   Throws on a malformed rule, a missing :id (a rule with no id has no cooldown
   key), or an unrecognised condition key. That last one is deliberate and is
   why compilation happens here: an ignored condition would make the rule fire
   more widely than written, so a typo would silently produce a rule matching
   every context. Registration is where the author can still see it.

   Compiling here also takes the condition interpretation off the hot path.
   `matches?` runs once per registered rule per tool call and the registry
   holds about 90 rules; rules are registered rarely and evaluated constantly.

   Returns the installed rule, carrying its compiled predicate in metadata."
  [r]
  (let [built (if (rule/activation-rule? r) r (rule/rule r))]
    (when-not (keyword? (:id built))
      (throw (ex-info "ActivationRule needs a keyword :id" {:rule built})))
    (rule/validate built)
    (let [compiled (rule/with-pred built)]
      (swap! registry assoc (:id built) compiled)
      compiled)))

(defn register-many!
  "Register every rule in `rs`. Returns the count installed."
  [rs]
  (count (mapv register! rs)))

(defn deregister!
  "Drop the rule under `id`. Returns nil."
  [id]
  (swap! registry dissoc id)
  nil)

(defn rules
  "Every registered rule, ordered by :id so activation is deterministic."
  []
  (mapv val (sort-by key @registry)))

(defn clear!
  "Empty the registry. For testing."
  []
  (reset! registry {})
  nil)

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> register! [:=> [:cat :map] rule/ValidRule])
(m/=> register-many! [:=> [:cat [:sequential :map]] [:int {:min 0}]])
(m/=> deregister! [:=> [:cat :keyword] :nil])
(m/=> rules [:=> [:cat] [:vector rule/ValidRule]])
(m/=> clear! [:=> [:cat] :nil])
