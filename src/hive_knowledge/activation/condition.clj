;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.activation.condition
  "A rule's `:when` as an OPEN set of condition kinds, compiled ONCE into a
   predicate.

   ## The defect this closes

   `rule/matches?` was a hand-rolled conjunction of three named helpers, so a
   condition kind could only be added by editing the dispatcher. Condition
   kinds are an open set. That is Cardinality-Decides-the-Construct, and the
   resolver multimethod fixed the same shape one layer down.

   ## Why COMPILED, which is the whole engineering content

   `matches?` runs once per registered rule per tool call, and the registry now
   holds about 90 rules (10 corrective plus 80 derived fleet rules). Rules are
   REGISTERED rarely and EVALUATED constantly, so the interpretation belongs at
   registration: `compile-when` folds a condition map into ONE function, and
   the hot path calls it.

   ## Where logic programming earns its place, and where it does not

   Worth stating because it decided this design. core.logic already runs in
   this subsystem, in the `:logic` RESOLVER, and it belongs there: that layer
   has a database to search, variables to unify, and negation-as-failure to
   express over a graph.

   The condition layer has none of that. Its ctx is a ground three key map
   (`:tool-name`, `:cues`, `:caller-id`). There is nothing to unify and nothing
   to search, so a logic engine would add a solver's cost and vocabulary to a
   propositional test. What was ACTUALLY missing is a boolean ALGEBRA: the flat
   map is a conjunction, and it cannot say \"(code AND write-form) OR (fs AND
   path)\". `:any-of` / `:all-of` / `:none-of` are that algebra, they nest, and
   they compile away to closures with no runtime interpreter at all.

   ## An unknown key REFUSES

   `->pred` has no permissive default. An ignored condition would make a rule
   fire MORE WIDELY than written, which is the worst failure available here: a
   typo would silently produce a rule that matches everything, burning the
   cooldown and the pin cap. Refusing at registration puts the error where it
   was typed.

   Pure. No IO."
  (:require [clojure.set :as set]
            [malli.core :as m]))

(defmulti ->pred
  "Predicate `(fn [ctx] -> boolean)` for ONE condition entry, dispatching on
   the condition key. A method receives `[k v]` and returns the predicate.

   Adding a condition kind is a `defmethod` here. Nothing else changes."
  (fn [k _v] k))

(defmethod ->pred :default
  [k v]
  (throw (ex-info "Unknown activation condition key"
                  {:condition/key k
                   :condition/value v
                   :condition/known (vec (sort (remove #{:default} (keys (methods ->pred)))))})))

;; =============================================================================
;; Leaf conditions
;; =============================================================================

(defmethod ->pred :tool
  [_ want]
  (let [s (set want)]
    (fn [{:keys [tool-name]}] (contains? s tool-name))))

(defmethod ->pred :cues
  [_ want]
  (let [s (set want)]
    (fn [{:keys [cues]}] (boolean (some s cues)))))

(defmethod ->pred :cues-all
  [_ want]
  (let [s (set want)]
    (fn [{:keys [cues]}] (set/subset? s (set cues)))))

(defmethod ->pred :not-cues
  [_ want]
  (let [s (set want)]
    (fn [{:keys [cues]}] (not (some s cues)))))

(defmethod ->pred :caller
  [_ want]
  (let [s (set want)]
    (fn [{:keys [caller-id]}] (contains? s caller-id))))

;; =============================================================================
;; The algebra — these nest, which is the point
;; =============================================================================

(declare compile-when)

(defmethod ->pred :all-of
  [_ conds]
  (let [preds (mapv compile-when conds)]
    (fn [ctx] (every? (fn [p] (p ctx)) preds))))

(defmethod ->pred :any-of
  [_ conds]
  (let [preds (mapv compile-when conds)]
    (fn [ctx] (boolean (some (fn [p] (p ctx)) preds)))))

(defmethod ->pred :none-of
  [_ conds]
  (let [preds (mapv compile-when conds)]
    (fn [ctx] (not-any? (fn [p] (p ctx)) preds))))

;; =============================================================================
;; Compilation
;; =============================================================================

(def always
  "The predicate of an empty condition. An empty `:when` matches every context
   deliberately, so a rule that should always be eligible needs no special
   casing; `:cooldown` is what bounds it."
  (constantly true))

(defn compile-when
  "Fold a condition map into ONE predicate `(fn [ctx] -> boolean)`.

   Entries are ANDed. An entry whose value is nil is skipped, preserving the
   old reading that an absent condition constrains nothing. An unrecognised key
   throws, here, at compile time.

   Returns `always` for an empty or all-nil map."
  [when-map]
  (let [preds (into []
                    (comp (remove (fn [[_ v]] (nil? v)))
                          (map (fn [[k v]] (->pred k v))))
                    (or when-map {}))]
    (case (count preds)
      0 always
      1 (first preds)
      2 (let [[a b] preds] (fn [ctx] (and (a ctx) (b ctx))))
      (fn [ctx] (every? (fn [p] (p ctx)) preds)))))

(defn valid?
  "True when `when-map` compiles. Used by callers that want to check a
   condition without installing the rule."
  [when-map]
  (try (compile-when when-map) true (catch Throwable _ false)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def WhenMap
  "A rule's `:when`: condition key -> value, nil or empty for `always`."
  [:maybe [:map-of :keyword :any]])

(def Pred
  "A compiled condition: activation ctx -> boolean."
  [:=> [:cat :map] :boolean])

(m/=> compile-when [:=> [:cat WhenMap] Pred])

(m/=> valid? [:=> [:cat :any] :boolean])

(def Ctx
  "The read-only activation context a condition reads. Open: the host may
   carry more keys, and an absent key constrains nothing."
  [:map
   [:tool-name {:optional true} [:maybe :string]]
   [:cues {:optional true} [:maybe [:or [:set :string] [:sequential :string]]]]
   [:caller-id {:optional true} [:maybe :string]]])
