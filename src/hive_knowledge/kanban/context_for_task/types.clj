;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.types
  "Domain types for context-for-task pipeline.

   Records (DDD value objects):
     Task              — kanban task input
     TaskKeywords      — extracted keyword bundle
     MemoryHit         — single memory search result
     Enrichment        — file-enrichment payload
     RankedContext     — merged + scored entries + kg seeds
     TaskContextResult — public output

   ContextError tagged variants (railway error track):
     :ctx/no-deps :ctx/timeout :ctx/store-failed :ctx/empty-input
     :ctx/search-failed :ctx/enrich-failed :ctx/kg-failed

   Constructors return Result (r/ok or r/err)."
  (:require [hive-dsl.result :as r]
            [malli.core :as m]))

;; =============================================================================
;; Records
;; =============================================================================

(defrecord Task              [id title description scope file-hints])
(defrecord TaskKeywords      [keywords file-paths tags])
(defrecord MemoryHit         [id type tags preview distance score])
(defrecord Enrichment        [summary ctx-refs l1 l2 l3 kg-node-ids])
(defrecord RankedContext     [entries kg-node-ids])
(defrecord TaskContextResult [ctx-refs kg-node-ids summary token-estimate stats])

;; =============================================================================
;; Smart constructors (Result-returning)
;; =============================================================================

(defn make-task
  "Build a Task from a map. Returns Result."
  [{:keys [id title description scope file-hints] :as m}]
  (if (and (or (nil? id) (string? id))
           (or (nil? title) (string? title)))
    (r/ok (->Task id title description scope (or file-hints [])))
    (r/err :ctx/empty-input {:detail "task requires string id+title" :input m})))

(defn make-task-keywords
  [{:keys [keywords file-paths tags]}]
  (r/ok (->TaskKeywords (vec (or keywords []))
                        (vec (or file-paths []))
                        (vec (or tags [])))))

(defn make-memory-hit
  [{:keys [id type tags preview distance score]}]
  (r/ok (->MemoryHit id type (vec (or tags []))
                     (or preview "")
                     (or distance 1.0)
                     (or score 0.0))))

(defn make-enrichment
  [{:keys [summary ctx-refs l1 l2 l3 kg-node-ids]}]
  (r/ok (->Enrichment summary ctx-refs l1 l2 l3 (vec (or kg-node-ids [])))))

(defn make-ranked-context
  [{:keys [entries kg-node-ids]}]
  (r/ok (->RankedContext (vec (or entries []))
                         (vec (or kg-node-ids [])))))

(defn make-task-context-result
  [{:keys [ctx-refs kg-node-ids summary token-estimate stats]}]
  (r/ok (->TaskContextResult (or ctx-refs {})
                             (vec (or kg-node-ids []))
                             (or summary "")
                             (or token-estimate 0)
                             (or stats {}))))

;; =============================================================================
;; ContextError variant constructors
;; =============================================================================

(def error-tags
  "Closed set of ContextError tags."
  #{:ctx/no-deps
    :ctx/timeout
    :ctx/store-failed
    :ctx/empty-input
    :ctx/search-failed
    :ctx/enrich-failed
    :ctx/kg-failed})

(defn context-error
  "Build a ContextError Result. Tag MUST be a member of error-tags.
   Detail is an arbitrary map with diagnostic data."
  ([tag]        (context-error tag {}))
  ([tag detail]
   (assert (contains? error-tags tag) (str "unknown ContextError tag: " tag))
   (r/err tag (if (map? detail) detail {:detail detail}))))

(defn err-no-deps        [detail] (context-error :ctx/no-deps        detail))
(defn err-timeout        [detail] (context-error :ctx/timeout        detail))
(defn err-store-failed   [detail] (context-error :ctx/store-failed   detail))
(defn err-empty-input    [detail] (context-error :ctx/empty-input    detail))
(defn err-search-failed  [detail] (context-error :ctx/search-failed  detail))
(defn err-enrich-failed  [detail] (context-error :ctx/enrich-failed  detail))
(defn err-kg-failed      [detail] (context-error :ctx/kg-failed      detail))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private OkOf
  "An ok Result whose value is an instance of record class `c`."
  (fn [^Class c]
    [:map [:ok [:fn {:error/message (str "should be a " (.getSimpleName c))}
                #(instance? c %)]]]))

(def ^:private ErrOf
  "An err Result tagged `tag` (a detail map without :error keeps the tag)."
  (fn [tag] [:map [:error [:= tag]]]))

(def ^:private InMap [:maybe [:map-of :keyword :any]])

(m/=> make-task
      [:=> [:cat InMap]
       [:or (OkOf Task) (ErrOf :ctx/empty-input)]])

(m/=> make-task-keywords [:=> [:cat InMap] (OkOf TaskKeywords)])

(m/=> make-memory-hit [:=> [:cat InMap] (OkOf MemoryHit)])

(m/=> make-enrichment [:=> [:cat InMap] (OkOf Enrichment)])

(m/=> make-ranked-context [:=> [:cat InMap] (OkOf RankedContext)])

(m/=> make-task-context-result [:=> [:cat InMap] (OkOf TaskContextResult)])

(def ^:private ErrorTag (into [:enum] (sort error-tags)))

(m/=> context-error
      [:function
       [:=> [:cat ErrorTag] [:map [:error :any]]]
       [:=> [:cat ErrorTag :any] [:map [:error :any]]]])

(def ^:private Detail
  "A detail map that does not overwrite the tag, or a non-map value (boxed
   under :detail)."
  [:or [:map-of [:and :keyword [:not= :error]] :any] :string :int :nil])

(m/=> err-no-deps       [:=> [:cat Detail] (ErrOf :ctx/no-deps)])
(m/=> err-timeout       [:=> [:cat Detail] (ErrOf :ctx/timeout)])
(m/=> err-store-failed  [:=> [:cat Detail] (ErrOf :ctx/store-failed)])
(m/=> err-empty-input   [:=> [:cat Detail] (ErrOf :ctx/empty-input)])
(m/=> err-search-failed [:=> [:cat Detail] (ErrOf :ctx/search-failed)])
(m/=> err-enrich-failed [:=> [:cat Detail] (ErrOf :ctx/enrich-failed)])
(m/=> err-kg-failed     [:=> [:cat Detail] (ErrOf :ctx/kg-failed)])
