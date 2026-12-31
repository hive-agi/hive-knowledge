;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.kondo-heal
  "Classify clj-kondo findings into macro false-positives vs genuine errors and
   synthesize a :lint-as config fragment. Pure — no IO; the enclosing-form
   resolver and macro oracle are injected ports.

   Finding:   {:type kw|str :message str :filename str :row int :col int :level kw|str}
   resolve-enclosing : finding -> head-qn-str | nil
   macro-oracle      : head-qn-str -> MacroKind"
  (:require [hive-dsl.adt :as adt :refer [defadt adt-case]]
            [malli.core :as m]))

;; ── Domain types ──────────────────────────────────────────────────────────

(defadt MacroKind
  "What a macro head resolves to for lint purposes."
  [:macro-kind/binding    {:target-qn string?}]
  [:macro-kind/generative {}]
  [:macro-kind/unknown    {}])

(defadt Classification
  "Per-finding outcome. Closed sum — new variants ripple to adt-case consumers."
  [:classification/genuine      {:finding map?}]
  [:classification/lint-as      {:macro-qn string? :target-qn string?}]
  [:classification/needs-hook   {:macro-qn string?}]
  [:classification/unclassified {:finding map? :reason keyword?}])

(def genuine-types
  "clj-kondo diagnostic types that are always real bugs."
  #{:invalid-arity :namespace-name-mismatch
    "invalid-arity" "namespace-name-mismatch"})

(def macro-fp-types
  "Diagnostic types that a macro can induce as a false positive."
  #{:unresolved-symbol "unresolved-symbol"})

;; ── Classifier strategies ─────────────────────────────────────────────────

(defprotocol FindingClassifier
  "Single-finding classification strategy. Returns a Classification, or nil to
   defer to the next classifier in the chain."
  (-classify [this finding]))

(defrecord GenuineTypeGuard [types]
  FindingClassifier
  (-classify [_ {:keys [type] :as finding}]
    (when (contains? types type)
      (classification :classification/genuine {:finding finding}))))

(defrecord MacroFalsePositiveClassifier [types resolve-enclosing macro-oracle]
  FindingClassifier
  (-classify [_ {:keys [type] :as finding}]
    (when (contains? types type)
      (if-let [head (resolve-enclosing finding)]
        (let [kind (macro-oracle head)]
          (adt-case MacroKind kind
                    :macro-kind/binding    (classification :classification/lint-as
                                                           {:macro-qn head :target-qn (:target-qn kind)})
                    :macro-kind/generative (classification :classification/needs-hook {:macro-qn head})
                    :macro-kind/unknown    (classification :classification/unclassified
                                                           {:finding finding :reason :unresolved-macro})))
        (classification :classification/unclassified
                        {:finding finding :reason :no-enclosing-form})))))

;; ── Plan ──────────────────────────────────────────────────────────────────

(defrecord HealPlan [lint-as needs-hook genuine unclassified])

(defn empty-plan [] (->HealPlan {} #{} [] []))

(defn- absorb
  "Fold one Classification into a HealPlan (exhaustive over variants)."
  [plan c]
  (adt-case Classification c
            :classification/genuine      (update plan :genuine conj (:finding c))
            :classification/lint-as      (update plan :lint-as assoc (:macro-qn c) (:target-qn c))
            :classification/needs-hook   (update plan :needs-hook conj (:macro-qn c))
            :classification/unclassified (update plan :unclassified conj
                                                 (select-keys c [:finding :reason]))))

;; ── Pipeline ──────────────────────────────────────────────────────────────

(defn classify-one
  "Promote a finding to a Classification via the first matching classifier."
  [classifiers finding]
  (or (some #(-classify % finding) classifiers)
      (classification :classification/unclassified
                      {:finding finding :reason :no-classifier})))

(defn plan
  "Fold findings into a HealPlan through an ordered classifier chain."
  [classifiers findings]
  (reduce (fn [p f] (absorb p (classify-one classifiers f)))
          (empty-plan) findings))

(defn default-classifiers
  "Standard chain: genuine-type guard, then macro false-positive classifier.
   ports = {:resolve-enclosing (finding -> head-qn|nil)
            :macro-oracle       (head-qn -> MacroKind)}"
  [{:keys [resolve-enclosing macro-oracle]}]
  [(->GenuineTypeGuard genuine-types)
   (->MacroFalsePositiveClassifier macro-fp-types resolve-enclosing macro-oracle)])

;; ── Boundary synthesis ────────────────────────────────────────────────────

(defn ->lint-as-config
  "Synthesize the clj-kondo config fragment (symbol keys/vals) from a HealPlan.
   Returns {} when there is nothing to register."
  [{:keys [lint-as]}]
  (if (seq lint-as)
    {:lint-as (into (sorted-map)
                    (map (fn [[k v]] [(symbol k) (symbol v)]))
                    lint-as)}
    {}))

;; ── Contracts ───────────────────────────────────────────────────────────────

(def ^:private KondoFinding
  [:map [:type {:optional true} [:maybe [:or :keyword :string]]]
   [:message {:optional true} [:maybe :string]]
   [:filename {:optional true} [:maybe :string]]
   [:row {:optional true} [:maybe :int]]
   [:col {:optional true} [:maybe :int]]
   [:level {:optional true} [:maybe [:or :keyword :string]]]])

(def ^:private ClassificationValue
  [:multi {:dispatch :adt/variant}
   [:classification/genuine
    [:map [:adt/type [:= :Classification]] [:adt/variant [:= :classification/genuine]]
     [:finding :map]]]
   [:classification/lint-as
    [:map [:adt/type [:= :Classification]] [:adt/variant [:= :classification/lint-as]]
     [:macro-qn :string] [:target-qn :string]]]
   [:classification/needs-hook
    [:map [:adt/type [:= :Classification]] [:adt/variant [:= :classification/needs-hook]]
     [:macro-qn :string]]]
   [:classification/unclassified
    [:map [:adt/type [:= :Classification]] [:adt/variant [:= :classification/unclassified]]
     [:finding :map] [:reason :keyword]]]])

(def ^:private Classifier
  [:fn {:gen/elements [(->GenuineTypeGuard genuine-types)]}
   #(satisfies? FindingClassifier %)])

(def ^:private HealPlanValue
  [:map [:lint-as [:map-of :string :string]]
   [:needs-hook [:set :string]]
   [:genuine [:vector :map]]
   [:unclassified [:vector [:map [:finding {:optional true} :map]
                            [:reason {:optional true} :keyword]]]]])

(def ^:private Ports
  [:map [:resolve-enclosing {:optional true} [:maybe ifn?]]
   [:macro-oracle {:optional true} [:maybe ifn?]]])

(m/=> empty-plan [:=> [:cat] HealPlanValue])
(m/=> classify-one [:=> [:cat [:sequential Classifier] KondoFinding] ClassificationValue])
(m/=> plan [:=> [:cat [:sequential Classifier] [:sequential KondoFinding]] HealPlanValue])
(m/=> default-classifiers [:=> [:cat Ports] [:vector Classifier]])
(m/=> ->lint-as-config
      [:=> [:cat [:map [:lint-as {:optional true} [:maybe [:map-of :string :string]]]]]
       [:map [:lint-as {:optional true} [:map-of :symbol :symbol]]]])
