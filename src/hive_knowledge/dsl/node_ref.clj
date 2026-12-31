;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.dsl.node-ref
  "The batch DSL's node-reference domain — what may legally sit in a node-id
   param (:from/:to/:node_id/...) BEFORE the executor resolves it.

   Stratum: pure leaf. No IO, no registry, no batch state — it takes a value and
   the set of op ids declared in the paragraph, and returns a decision.

   The domain has exactly four inhabitants, so it is a closed ADT rather than a
   cond blob:

     :node-ref/literal    a concrete node id            -> persist as-is
     :node-ref/bare-op    `$0` sugar                    -> expand to a canonical ref
     :node-ref/canonical  `$ref:$0.data.id`             -> executor resolves it
     :node-ref/dangling   `$…` naming no op in scope    -> NEVER persist

   `dangling` exists because of a real incident: unresolved placeholders were
   written to the KG as literal node ids, minting phantom hubs ($1 accumulated 52
   edges) that skew every degree-reading algorithm. Naming the variant makes the
   bad state impossible to ignore — adt-case forces it to be handled."
  (:require [clojure.string :as str]
            [hive-dsl.adt :refer [defadt adt-case]]
            [malli.core :as m]))

;; =============================================================================
;; Value Objects
;; =============================================================================

(def OpId
  "An auto-assigned batch operation id: $0, $1, $2 ..."
  [:re #"^\$\d+$"])

(def DeclaredOpId
  "Any op id that may be declared in one batch paragraph.

   Wider than OpId on purpose: the DSL auto-assigns $0/$1/..., but the
   `operations` surface lets the caller name its own ops (and hive-mcp mints
   `op-<uuid>` for unnamed ones). Classification matches a node-id param
   against the ids actually declared, so the id vocabulary must admit both."
  [:and :string [:fn {:error/message "op id must be non-blank"}
                 (complement str/blank?)]])

(def CanonicalRef
  "A cross-op reference the batch executor knows how to resolve:
   $ref:<op-id>[.path.to.value]."
  [:re #"^\$ref:"])

(def ^:private ref-prefix "$ref:")

(def ^:private id-path
  "The path into an op-result that yields the created entry's id.

   `.data.id`: the executor resolves refs against the op-result ENVELOPE
   {:id <op-id> :result <raw> :data <parsed>} — `:data` holds the parsed entry
   with its id; the envelope's own `:id` is the op id ($0), never a node id."
  ".data.id")

(def SafeNodeIdParam
  "What a node-id param may hold AFTER compilation: a concrete id, or a canonical
   $ref the executor will resolve. Never a bare placeholder — that is the whole
   invariant.

   Validation is strict; generation is steered by :gen/fmap so mg/generator does
   not need a regex-string generator (test.chuck) to produce samples."
  [:and
   [:string {:gen/fmap (fn [s] (str "id-" s))}]
   [:fn {:error/message "unresolved placeholder — must not reach a store"}
    (fn [s] (or (not (str/starts-with? s "$"))
                (str/starts-with? s ref-prefix)))]])

(def ResolvableNodeRef
  "A NodeRef that render can safely turn into a persistable param: everything
   except :node-ref/dangling. This is the domain of the render theorem."
  [:multi {:dispatch :adt/variant}
   [:node-ref/literal   [:map [:adt/variant [:= :node-ref/literal]]
                         [:value [:string {:gen/fmap (fn [s] (str "id-" s))}]]]]
   [:node-ref/bare-op   [:map [:adt/variant [:= :node-ref/bare-op]]
                         [:op-id [:string {:gen/fmap (fn [s] (str "$" (count s)))}]]]]
   [:node-ref/canonical [:map [:adt/variant [:= :node-ref/canonical]]
                         [:ref [:string {:gen/fmap (fn [s] (str "$ref:$0." s))}]]]]])

(def DanglingNodeRef
  "The variant that must never be persisted."
  [:map
   [:adt/variant [:= :node-ref/dangling]]
   [:value [:string {:gen/fmap (fn [s] (str "$" s))}]]])

;; =============================================================================
;; Domain ADT — the four things a node-id param can be
;; =============================================================================

(defadt NodeRef
  "Classification of a node-id param value, prior to resolution."
  [:node-ref/literal   {:value string?}]
  [:node-ref/bare-op   {:op-id string?}]
  [:node-ref/canonical {:ref   string?}]
  [:node-ref/dangling  {:value string?}])

;; =============================================================================
;; Classification Rules — one record per rule (ISP), chained (OCP)
;; =============================================================================

(defprotocol INodeRefRule
  "One classification rule.

   Returns a NodeRef variant when the rule recognizes the value, or nil to defer
   to the next rule in the chain. Adding a rule means adding a record — no
   existing rule, and not `classify`, has to change."
  (-classify [this value op-ids]
    "Value + the op ids declared in this paragraph -> NodeRef, or nil to defer."))

(defrecord CanonicalRefRule []
  INodeRefRule
  (-classify [_ value _op-ids]
    (when (str/starts-with? value ref-prefix)
      (node-ref :node-ref/canonical {:ref value}))))

(defrecord BareOpRefRule []
  INodeRefRule
  (-classify [_ value op-ids]
    (when (contains? op-ids value)
      (node-ref :node-ref/bare-op {:op-id value}))))

(defrecord DanglingRule []
  INodeRefRule
  (-classify [_ value _op-ids]
    (when (str/starts-with? value "$")
      (node-ref :node-ref/dangling {:value value}))))

(defrecord LiteralRule []
  INodeRefRule
  (-classify [_ value _op-ids]
    (node-ref :node-ref/literal {:value value})))

(def default-rules
  "The chain, most-specific first. LiteralRule is total, so the chain never falls
   through. Order is the contract: BareOpRefRule must precede DanglingRule, or
   every `$0` would be classified as garbage."
  [(->CanonicalRefRule)
   (->BareOpRefRule)
   (->DanglingRule)
   (->LiteralRule)])

;; =============================================================================
;; Pure Calculations
;; =============================================================================

(defn classify
  "Classify a node-id param value into a NodeRef, using an injected rule chain
   (DIP — a caller may extend or reorder it without touching this fn)."
  ([value op-ids] (classify value op-ids default-rules))
  ([value op-ids rules]
   (some #(-classify % value op-ids) rules)))

(defn render
  "NodeRef -> the string that belongs in the compiled operation.

   Total over the ADT: adt-case makes a new variant a compile-time obligation.
   A dangling ref renders unchanged on purpose — throwing is not this stratum's
   job. It is surfaced by `dangling?` and, failing that, refused at the write
   boundary by hive-mcp.knowledge-graph.schema/valid-node-id?."
  [ref]
  (adt-case NodeRef ref
            :node-ref/literal   (:value ref)
            :node-ref/bare-op   (str ref-prefix (:op-id ref) id-path)
            :node-ref/canonical (:ref ref)
            :node-ref/dangling  (:value ref)))

(def ^:private dangling-validator
  "Compiled once — m/validate would rebuild the validator on every call."
  (m/validator DanglingNodeRef))

(defn dangling?
  "Is this an unresolvable placeholder — a ref that names no op in its paragraph?

   Validates the DanglingNodeRef SCHEMA rather than peeking at :adt/variant, so
   the predicate and the schema cannot drift apart: a malformed dangling map is
   not a dangling ref. (Schema-synthesized corruption tests caught exactly that
   drift — a variant-only check happily accepted a ref with its :value dropped.)"
  [ref]
  (dangling-validator ref))

(m/=> classify
  [:function
   [:=> [:cat :string [:set DeclaredOpId]] [:map [:adt/variant :keyword]]]
   [:=> [:cat :string [:set DeclaredOpId] [:sequential [:fn {:gen/schema :nil
                                                              :gen/fmap (fn [_] (->LiteralRule))}
                                                         #(satisfies? INodeRefRule %)]]]
    [:maybe [:map [:adt/variant :keyword]]]]])

;; =============================================================================
;; Contracts (malli, Rung 2)
;; =============================================================================

(m/=> render [:=> [:cat :map] :string])

(m/=> dangling? [:=> [:cat :map] :boolean])