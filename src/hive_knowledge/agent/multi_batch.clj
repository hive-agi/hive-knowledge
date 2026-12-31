(ns hive-knowledge.agent.multi-batch
  "Batch operation orchestration algorithms extracted from hive-mcp.

   This module contains orchestration intelligence for multi-tool
   batch execution with dependency resolution, reference threading, and wave-based
   parallel execution. Originally developed for hive-mcp, now preserved as
   knowledge for reference and potential re-implementation.

   Registry keys: :bx/a through :bx/j

   Core algorithms:
   - Reference parsing and resolution ($ref:op-id.path.to.value)
   - Dependency validation and cycle detection
   - Wave assignment via topological sort
   - Parallel execution with bounded-pmap"
  (:require [clojure.string :as str]
            [clojure.data.json :as json]
            [hive-weave.parallel :as wp]
            [hive-dsl.result :refer [rescue]]
            [hive-knowledge.dsl.param-domain :as pd]
            [malli.core :as m]))

;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; Original implementation: fb42a14~1..fa98b38 src/hive_mcp/tools/multi.clj

;; =============================================================================
;; $ref Resolution — Result Reference Threading (Phase 1)
;; =============================================================================
;;
;; Operations can reference results of previous operations using $ref syntax:
;;   "$ref:op-id.path.to.value"
;;
;; Example batch:
;;   [{:id "a" :tool "memory" :command "add" :content "hello" :type "note"}
;;    {:id "b" :tool "kg" :command "edge"
;;     :from "$ref:a.data.id" :to "node-2" :relation "implements"
;;     :depends_on ["a"]}]
;;
;; Result enrichment: each completed op result gets a :data key containing
;; auto-parsed JSON content from MCP text responses.
;;
;; Navigation paths:
;;   $ref:op-id.data.X    — parsed result field (most common)
;;   $ref:op-id.success   — boolean success flag
;;   $ref:op-id.result    — raw MCP handler response
;;   $ref:op-id           — full op result map

(def ^:private ref-not-found
  "Sentinel for unresolvable $ref (op-id not in results)."
  ::ref-not-found)

(defn ref?
  "Check if a value is a $ref string."
  [v]
  (and (string? v) (str/starts-with? v "$ref:")))

;; Registry key: :bx/a
(defn parse-ref
  "Parse a $ref string. Returns {:op-id str :path [str...]} or nil.
   \"$ref:op-1.data.id\" => {:op-id \"op-1\" :path [\"data\" \"id\"]}
   \"$ref:op-1\"         => {:op-id \"op-1\" :path []}
   \"not-a-ref\"         => nil"
  [s]
  (when (ref? s)
    (let [ref-body (subs s 5)
          dot-idx  (str/index-of ref-body ".")]
      (if dot-idx
        {:op-id (subs ref-body 0 dot-idx)
         :path  (str/split (subs ref-body (inc dot-idx)) #"\.")}
        {:op-id ref-body
         :path  []}))))

;; Registry key: :bx/b
(defn extract-result-data
  "Extract structured data from an MCP handler result.
   Attempts to parse JSON from text content for $ref navigation.
   Falls back to raw result if parsing fails."
  [handler-result]
  (cond
    ;; Nil result
    (nil? handler-result)
    nil

    ;; MCP format: {:content [{:type \"text\" :text \"json\"}]}
    (and (map? handler-result)
         (:content handler-result)
         (sequential? (:content handler-result)))
    (if-let [text-item (first (filter #(= "text" (:type %)) (:content handler-result)))]
      (if-let [text (:text text-item)]
        (rescue handler-result
          (json/read-str text :key-fn keyword))
        handler-result)
      handler-result)

    ;; MCP format: {:type \"text\" :text \"json\"}
    (and (map? handler-result)
         (= "text" (:type handler-result)))
    (if-let [text (:text handler-result)]
      (rescue handler-result
        (json/read-str text :key-fn keyword))
      handler-result)

    ;; Already structured data — pass through
    :else
    handler-result))

;; Registry key: :bx/c
(defn resolve-ref
  "Resolve a parsed ref against results-by-id.
   Returns resolved value when op-id found (nil is valid — path may not exist).
   Returns ::ref-not-found when op-id is missing from results."
  [{:keys [op-id path]} results-by-id]
  (if (contains? results-by-id op-id)
    (let [op-result (get results-by-id op-id)]
      (if (empty? path)
        op-result
        (get-in op-result (mapv keyword path))))
    ref-not-found))

;; Registry key: :bx/d
(defn resolve-refs-in-value
  "Recursively walk a value, resolving $ref strings against results.
   Strings: resolve if $ref, pass through otherwise.
   Maps: resolve values (keys unchanged).
   Vectors/seqs: resolve elements.
   Other types: pass through."
  [v results-by-id]
  (cond
    (ref? v)
    (if-let [parsed (parse-ref v)]
      (let [resolved (resolve-ref parsed results-by-id)]
        (if (identical? ref-not-found resolved) v resolved))
      v)

    (string? v) v

    (map? v)
    (reduce-kv (fn [m k val]
                 (assoc m k (resolve-refs-in-value val results-by-id)))
               {}
               v)

    (sequential? v)
    (mapv #(resolve-refs-in-value % results-by-id) v)

    :else v))

;; Registry key: :bx/e
(defn resolve-op-refs
  "Resolve all $ref strings in an operation's ref-walkable (addressable)
   params. Meta keys are batch plumbing and prose params are quotation —
   neither is ever resolved."
  [op results-by-id]
  (reduce-kv (fn [m k v]
               (if (= :param/addressable (pd/param-role k))
                 (assoc m k (resolve-refs-in-value v results-by-id))
                 m))
             op
             op))

;; Registry key: :bx/f
(defn collect-ref-op-ids
  "Collect all op-ids referenced via $ref in an operation's ref-walkable
   (addressable) params — prose params are quotation and contribute nothing.
   Returns a set of op-id strings. Used for validation.

   Pure FP implementation: no atoms, purely recursive collection."
  [op]
  (letfn [(walk [v]
            (cond
              (ref? v)
              (if-let [{:keys [op-id]} (parse-ref v)]
                #{op-id}
                #{})

              (map? v)
              (reduce into #{} (map walk (vals v)))

              (sequential? v)
              (reduce into #{} (map walk v))

              :else #{}))]
    (reduce into #{} (map (fn [[_ v]] (walk v)) (pd/ref-walkable-entries op)))))

;; Registry key: :bx/g
(defn validate-ref-deps
  "Check that all $ref op-ids are declared in depends_on.
   Returns error vector."
  [ops]
  (into []
        (mapcat (fn [{:keys [id depends_on] :as op}]
                  (let [ref-ids (collect-ref-op-ids op)
                        dep-set (set (or depends_on []))]
                    (keep (fn [ref-id]
                            (when-not (contains? dep-set ref-id)
                              (str "Operation '" id "' has $ref to '" ref-id
                                   "' but doesn't declare it in depends_on")))
                          ref-ids))))
        ops))

;; =============================================================================
;; Cycle Detection — Kahn's Algorithm
;; =============================================================================

;; Registry key: :bx/h
(defn detect-cycles
  "Detect circular dependencies using Kahn's algorithm. Returns error vector."
  [ops]
  (let [in-degree (reduce (fn [m {:keys [id depends_on]}]
                            (reduce (fn [m' _dep]
                                      (update m' id (fnil inc 0)))
                                    (update m id (fnil identity 0))
                                    depends_on))
                          {}
                          ops)
        fwd       (reduce (fn [m {:keys [id depends_on]}]
                            (reduce (fn [m' dep]
                                      (update m' dep (fnil conj []) id))
                                    m
                                    depends_on))
                          {}
                          ops)
        queue     (into clojure.lang.PersistentQueue/EMPTY
                        (keep (fn [[id deg]] (when (zero? deg) id)) in-degree))]
    (loop [q      queue
           sorted []
           deg    in-degree]
      (if (empty? q)
        (if (< (count sorted) (count ops))
          [(str "Circular dependency detected among: "
                (str/join ", " (remove (set sorted) (map :id ops))))]
          [])
        (let [node     (peek q)
              q'       (pop q)
              children (get fwd node [])
              [q'' deg'] (reduce (fn [[q d] child]
                                   (let [new-deg (dec (get d child))]
                                     [(if (zero? new-deg) (conj q child) q)
                                      (assoc d child new-deg)]))
                                 [q' deg]
                                 children)]
          (recur q'' (conj sorted node) deg'))))))

;; =============================================================================
;; Wave Assignment — Topological Sort into Dependency-Ordered Groups
;; =============================================================================

;; Registry key: :bx/i
(defn assign-waves
  "Assign operations to execution waves based on dependencies.
   Independent ops run in the same wave (parallel). Dependent ops
   are in later waves.

   Returns ops with :wave key added, sorted by wave number.
   Uses Kahn's topological sort to determine wave ordering."
  [ops]
  (let [ops-by-id (into {} (map (juxt :id identity) ops))
        ;; Build in-degree map
        in-degree (reduce (fn [m {:keys [id depends_on]}]
                            (assoc m id (count (or depends_on []))))
                          {}
                          ops)
        ;; Build forward adjacency: dep -> [dependents]
        fwd       (reduce (fn [m {:keys [id depends_on]}]
                            (reduce (fn [m' dep]
                                      (update m' dep (fnil conj []) id))
                                    m
                                    (or depends_on [])))
                          {}
                          ops)]
    (loop [deg       in-degree
           wave-num  1
           result    []]
      (let [ready (keep (fn [[id d]] (when (zero? d) id)) deg)]
        (if (empty? ready)
          result  ;; All assigned
          (let [;; Assign current wave
                wave-ops (mapv (fn [id] (assoc (get ops-by-id id) :wave wave-num))
                               ready)
                ;; Remove processed nodes, decrement dependents
                remaining-deg (reduce (fn [d id] (dissoc d id)) deg ready)
                updated-deg   (reduce (fn [d ready-id]
                                        (reduce (fn [d' child]
                                                  (if (contains? d' child)
                                                    (update d' child dec)
                                                    d'))
                                                d
                                                (get fwd ready-id [])))
                                      remaining-deg
                                      ready)]
            (recur updated-deg (inc wave-num) (into result wave-ops))))))))

;; =============================================================================
;; Wave Execution - Bounded Parallel Execution
;; =============================================================================

;; Registry key: :bx/j
(defn execute-wave
  "Execute all operations in a single wave under the caller's dynamic bindings.
   Operations within a wave run via bounded-pmap.
   Returns vector of op results.

   execute-op-fn: (op) -> op-result (caller provides this)"
  [wave-ops execute-op-fn]
  (let [exec-one (bound-fn* execute-op-fn)]
    (if (<= (count wave-ops) 1)
      (mapv exec-one wave-ops)
      (vec (wp/bounded-pmap {:concurrency 3 :timeout-ms 30000}
                            exec-one wave-ops)))))

;; extract-result-data takes any MCP result and answers its parsed JSON or
;; the result itself: :any -> :any, so it is exempted in the batch-01 gate.

;; =============================================================================
;; Contracts
;; =============================================================================

(def ParsedRef [:map [:op-id :string] [:path [:vector :string]]])

(def ResultsById
  "op-id -> op result, as accumulated by the batch executor."
  [:map-of :any :any])

(def Op
  "One batch operation. Open: its params are the tool's own."
  [:map
   [:id {:optional true} :any]
   [:depends_on {:optional true} [:maybe [:sequential :any]]]])

(m/=> ref? [:=> [:cat :any] :boolean])
(m/=> parse-ref [:=> [:cat :any] [:maybe ParsedRef]])
(m/=> resolve-ref [:=> [:cat [:map [:op-id :any] [:path {:optional true} [:maybe [:sequential :string]]]] ResultsById] :any])
(m/=> resolve-refs-in-value [:=> [:cat :any ResultsById] :any])
(m/=> resolve-op-refs [:=> [:cat Op ResultsById] :map])
(m/=> collect-ref-op-ids [:=> [:cat Op] [:set :string]])
(m/=> validate-ref-deps [:=> [:cat [:sequential Op]] [:vector :string]])
(m/=> detect-cycles [:=> [:cat [:sequential Op]] [:vector :string]])
(m/=> assign-waves [:=> [:cat [:sequential Op]] [:vector [:map [:wave pos-int?]]]])
(m/=> execute-wave [:=> [:cat [:sequential :any] ifn?] [:vector :any]])

(comment
  ;; Example usage:
  (def ops [{:id "a" :tool "memory" :command "add" :content "hello"}
            {:id "b" :tool "kg" :command "edge"
             :from "$ref:a.data.id" :to "node-2"
             :depends_on ["a"]}])

  ;; Validate
  (validate-ref-deps ops)
  ;; => []

  (detect-cycles ops)
  ;; => []

  ;; Assign waves
  (assign-waves ops)
  ;; => [{:id "a" ... :wave 1}
  ;;     {:id "b" ... :wave 2}]

  ;; Execute (with mock execute-op-fn)
  (let [results-by-id (atom {})
        execute-op (fn [op]
                     (let [_resolved (resolve-op-refs op @results-by-id)
                           result {:id (:id op) :success true :data {:id (str (:id op) "-result")}}]
                       (swap! results-by-id assoc (:id op) result)
                       result))]
    (execute-wave (filter #(= 1 (:wave %)) (assign-waves ops)) execute-op)))
