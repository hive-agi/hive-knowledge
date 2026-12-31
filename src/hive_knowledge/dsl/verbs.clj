(ns hive-knowledge.dsl.verbs
  "DSL verb compilation implementation for hive-mcp.

   Compiles DSL sentences into batch operations with auto-wired $ref dependencies.

   Sentence format: [verb-string params-map]
   Compiled output: operations vector with :id and :depends_on

   Strata (each calls only downward):

     boundary   default-parser        the one effect — is hive-mcp on the classpath?
     pipeline   compile-verbs         paragraph -> operations
     promoters  assign-id             op -> op, one level of abstraction each
                resolve-node-refs
                wire-dependencies
     leaf       hive-knowledge.dsl.node-ref   what a node-id param IS

   Registry keys:
     :dv/compile     — compile-verbs (sentences -> operations)
     :dv/compile-ops — compile-ops (operations -> operations; same promoters
                       minus assign-id, for callers that already named their ops)

   Design decision: 20260211212019-b8499942 (Multi DSL plan, Phase 2)"
  (:require [malli.core :as m]
            [hive-knowledge.dsl.node-ref :as nref]
            [hive-knowledge.dsl.param-domain :as pd]))

;; =============================================================================
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;;
;; This file is part of hive-knowledge.
;;
;; See LICENSE.
;; =============================================================================

;; =============================================================================
;; Vocabulary
;; =============================================================================

(def node-ref-keys
  "Params whose value IS a KG node id. Bare `$0` shorthand is only expanded here —
   never in content or prose, where a literal `$0` must survive untouched."
  #{:from :to :from_node :to_node :node_id :start_node})

(def Sentence
  "A DSL sentence: [verb params]."
  [:tuple :string [:maybe :map]])

(def Operation
  "A compiled batch operation. Open map — tools carry their own params.
   The node-reference vocabulary lives one stratum down, in dsl.node-ref."
  [:map
   [:id nref/OpId]
   [:tool {:optional true} :string]
   [:command {:optional true} :string]
   [:depends_on {:optional true} [:sequential nref/OpId]]
   [:error {:optional true} :any]])

;; =============================================================================
;; Parser Port (DIP) — the sole effectful seam
;; =============================================================================

(defprotocol ISentenceParser
  "Turns DSL sentences into unvalidated operation maps.

   A port, so the pure compiler below never reaches for the classpath: tests
   inject a stub, production injects hive-mcp."
  (-parse [this sentences] "Sentences -> vector of operation maps."))

(defrecord HiveMcpParser [parse-fn]
  ISentenceParser
  (-parse [_ sentences] (parse-fn sentences)))

(defrecord UnavailableParser []
  ISentenceParser
  (-parse [_ sentences]
    (mapv (fn [[verb params]]
            (merge {:error :parse-dsl-not-available :verb verb}
                   (when (map? params) params)))
          sentences)))

(defn default-parser
  "Boundary: resolve hive-mcp's parse-dsl, or fall back to a parser that marks
   every sentence unparseable. The only place this ns touches the world."
  []
  (if-let [parse-fn (some-> (requiring-resolve 'hive-mcp.dsl.verbs/parse-dsl) deref)]
    (->HiveMcpParser parse-fn)
    (->UnavailableParser)))

;; =============================================================================
;; Pure Calculations
;; =============================================================================

(defn- failed?
  "Has an earlier stage already rejected this op? Every promoter is a no-op after
   that, so the pipeline reads as a straight line instead of nested ifs."
  [op]
  (contains? op :error))

(defn- op-ids
  "The ids this paragraph declares: $0 .. $n-1."
  [ops]
  (into #{} (map #(str "$" %)) (range (count ops))))

(defn- collect-refs
  "Every $ref:<op-id> this op points at, looking only at ref-walkable
   (addressable) params — a `$ref:` inside prose is quotation and wires
   no dependency.

   The character class MUST include `$` so the auto-assigned ids ($0, $1, ...)
   resolve. Uses re-seq, not re-find: one op can carry several refs (a k> with
   both :from and :to), and re-find would see only the first."
  [op]
  (let [ref-pattern  #"\$ref:([\$a-zA-Z0-9_-]+)(?:\.[^\s}]*)?"
        extract-refs (fn [s] (mapv second (re-seq ref-pattern s)))]
    (into #{}
          (comp (filter string?) (mapcat extract-refs))
          (tree-seq coll? seq (into {} (pd/ref-walkable-entries op))))))

(defn- explicit-deps
  "Deps the caller declared by hand, normalized to a set."
  [op]
  (let [d (:depends_on op)]
    (cond
      (string? d)     #{d}
      (sequential? d) (set d)
      :else           #{})))

(defn- classify-node-refs
  "{param-key -> NodeRef} for every node-id param present.
   The decision belongs to the node-ref leaf; this only traverses."
  [op ids]
  (into {}
        (keep (fn [k]
                (let [v (get op k)]
                  (when (string? v)
                    [k (nref/classify v ids)]))))
        node-ref-keys))

(defn- dangling-values
  "{param-key -> offending-string} for refs that name no op in this paragraph."
  [refs]
  (into {}
        (comp (filter (comp nref/dangling? val))
              (map (fn [[k ref]] [k (:value ref)])))
        refs))

;; =============================================================================
;; Promoters — op -> op, one level of abstraction each
;; =============================================================================

(defn- assign-id
  "Name the operation by its position: $0, $1, ..."
  [op idx]
  (assoc op :id (str "$" idx)))

(defn- resolve-node-refs
  "Rewrite node-id params through the node-ref domain.

   A `$`-prefixed value naming no op in this paragraph cannot resolve to
   anything, so the op is rejected here — that is the incident this layer exists
   to prevent, and it must not reach a store."
  [op ids]
  (if (failed? op)
    op
    (let [refs     (classify-node-refs op ids)
          dangling (dangling-values refs)]
      (if (seq dangling)
        (assoc op :error :dsl/dangling-node-ref :dangling dangling)
        (reduce-kv (fn [o k ref] (assoc o k (nref/render ref))) op refs)))))

(defn- wire-dependencies
  "Declare what this op waits on: what the caller said, plus every $ref it holds."
  [op]
  (if (failed? op)
    op
    (let [deps (into (explicit-deps op) (collect-refs op))]
      (cond-> op
        (seq deps) (assoc :depends_on (vec (sort deps)))))))

;; =============================================================================
;; Pipeline (Registry :dv/compile)
;; =============================================================================

(defn- compile-op
  "One sentence -> one operation. Three promoters, in order."
  [ids idx op]
  (-> op
      (assign-id idx)
      (resolve-node-refs ids)
      (wire-dependencies)))

(defn compile-verbs
  "Compile DSL sentences into a fully-resolved batch operations vector.

   Registry key: :dv/compile

   Node-id params (:from/:to/:node_id/...) are routed through the node-ref
   domain, so a bare op id is sugar for the canonical reference:
   `:from \"$0\"` compiles to `:from \"$ref:$0.data.id\"`.

   Args:
     sentences — vector of [verb params] tuples
     parser    — optional ISentenceParser (defaults to the hive-mcp boundary)

   Example:
     (compile-verbs [[\"m+\" {:c \"note\" :t \"axiom\"}]
                     [\"k>\" {:from \"$0\" :to \"node-2\" :rel \"implements\"}]])

     =>
     [{:id \"$0\" :tool \"memory\" :command \"add\" :content \"note\" :type \"axiom\"}
      {:id \"$1\" :tool \"kg\" :command \"edge\" :from \"$ref:$0.data.id\" :to \"node-2\"
       :relation \"implements\" :depends_on [\"$0\"]}]"
  ([sentences]
   (compile-verbs sentences (default-parser)))
  ([sentences parser]
   (let [ops (-parse parser sentences)
         ids (op-ids ops)]
     (into [] (map-indexed (partial compile-op ids)) ops))))

(defn compile-ops
  "Apply the promoter chain to operations that already carry their own ids.

   Registry key: :dv/compile-ops

   `compile-verbs` runs assign-id -> resolve-node-refs -> wire-dependencies over
   DSL sentences. Callers that hand in raw operations have already named their
   ops, so they need the last two promoters and not the first. Without this the
   `operations` surface gets no node-ref treatment at all and a param naming a
   sibling op is stored verbatim as a node id.

   Both remaining promoters are required together: resolving `:from \"m1\"` to
   `$ref:m1.data.id` CREATES a cross-op dependency, and validate-ref-deps
   rejects a ref whose op does not declare it. Resolving without wiring would
   turn a working batch into a validation error.

   Ids come from each op's declared :id, NOT from `op-ids` — that one
   synthesizes the DSL's positional $0..$n-1, which says nothing about a
   caller-chosen id. So `:from \"m1\"` resolves when some op has `:id \"m1\"`.
   A `$`-prefixed value naming no declared op is dangling and marks the op
   :dsl/dangling-node-ref rather than letting a placeholder reach a store.

   Idempotent: an already-canonical `$ref:` renders unchanged and re-deriving
   :depends_on from the same refs yields the same sorted vector, so applying
   this to DSL-compiled ops is a no-op."
  [ops]
  (let [ids (into #{} (keep :id) ops)]
    (mapv (fn [op] (-> op (resolve-node-refs ids) (wire-dependencies))) ops)))

;; =============================================================================
;; Contracts (malli, Rung 2)
;; =============================================================================

(def ^:private SentenceParser
  "An ISentenceParser port value. Generates the classpath-free fallback."
  [:fn {:gen/elements [(->UnavailableParser)]
        :error/message "should satisfy ISentenceParser"}
   #(satisfies? ISentenceParser %)])

(m/=> default-parser [:=> [:cat] SentenceParser])

(m/=> collect-refs [:=> [:cat [:maybe :any]] [:set :string]])

(m/=> explicit-deps [:=> [:cat :map] [:set :string]])

(m/=> classify-node-refs [:=> [:cat :map [:set nref/DeclaredOpId]] [:map-of :keyword :map]])

(m/=> dangling-values [:=> [:cat [:map-of :keyword :map]] [:map-of :keyword :string]])

(m/=> assign-id [:=> [:cat :map :int] Operation])

(m/=> resolve-node-refs [:=> [:cat :map [:set nref/DeclaredOpId]] :map])

(m/=> compile-ops [:=> [:cat [:sequential :map]] [:sequential :map]])

(m/=> wire-dependencies [:=> [:cat :map] :map])

(m/=> compile-verbs [:function
                     [:=> [:cat [:sequential Sentence]] [:sequential Operation]]
                     [:=> [:cat [:sequential Sentence] :any] [:sequential Operation]]])