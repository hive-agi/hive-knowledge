;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW)
;;
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-knowledge.kanban.context-for-task.adapters
  "Concrete adapters wrapping `requiring-resolve` calls.

   Behavior parity with the legacy in-orchestrator implementations is
   the W1 contract — these are *literal* relocations of the existing IO
   so callers can be migrated without semantic change."
  (:require [clojure.string :as str]
            [hive-dsl.result :as r]
            [hive-knowledge.kanban.context-for-task.ports :as p]
            [hive-knowledge.kanban.read :as kanban-read]
            [malli.core :as m]
            [hive-knowledge.kanban.schemas :as ks]))

;; =============================================================================
;; Resolution helper
;; =============================================================================

(defn- resolve-api!
  "Resolve a fully qualified symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ctx/dependency-unavailable {:symbol sym})))

(def ^:const default-max-memory-results 5)
(def ^:const default-max-output-chars   3000)

;; =============================================================================
;; Memory search adapter
;; =============================================================================

(defn- do-search-memory
  [keywords scope max-results]
  (r/rescue []
            (when-let [search-fn (:ok (resolve-api!
                                       'hive-mcp.tools.memory.search/handle-search-semantic))]
              (let [query  (str/join " " (take 10 keywords))
                    result (search-fn {:query        query
                                       :limit        max-results
                                       :scope        scope
                                       :exclude_tags []})
                    text   (when (map? result) (:text result))
                    parsed (when (string? text)
                             (r/guard Exception nil
                                      ((requiring-resolve 'clojure.data.json/read-str)
                                       text :key-fn keyword)))]
                (cond
                  (sequential? parsed)            parsed
                  (sequential? (:results parsed)) (:results parsed)
                  :else                           [])))))

(defrecord ResolveSearchAdapter [max-results]
  p/MemorySearch
  (search [_ keywords scope]
    (do-search-memory keywords scope (or max-results default-max-memory-results))))

(defn ->resolve-search-adapter
  ([] (->resolve-search-adapter default-max-memory-results))
  ([max-results] (->ResolveSearchAdapter max-results)))

;; =============================================================================
;; Enrichment adapter
;; =============================================================================

(defn- do-enrich-files
  [file-paths keywords scope budget]
  (r/rescue nil
            (when (seq file-paths)
              (when-let [enrich-fn (:ok (resolve-api!
                                         'hive-knowledge.enrichment.envelope/enrich!))]
                (when-let [make-seed (:ok (resolve-api!
                                           'hive-knowledge.enrichment.data/make-seed))]
                  (let [seed   (make-seed {:query  (str/join " " (take 5 keywords))
                                           :scope  scope
                                           :paths  file-paths
                                           :depth  :shallow
                                           :budget budget})
                        result (enrich-fn seed)]
                    (when-not (:error result)
                      result)))))))

(defrecord ResolveEnrichmentAdapter [budget]
  p/EnrichmentService
  (enrich [_ paths keywords scope]
    (do-enrich-files paths keywords scope (or budget default-max-output-chars))))

(defn ->resolve-enrichment-adapter
  ([] (->resolve-enrichment-adapter default-max-output-chars))
  ([budget] (->ResolveEnrichmentAdapter budget)))

;; =============================================================================
;; Context store adapter
;; =============================================================================

(defn- do-put-batch!
  [batch]
  (r/rescue {}
            (when-let [put-batch-fn (:ok (resolve-api!
                                          'hive-mcp.channel.context-store/context-put-batch!))]
              (if (seq batch)
                (put-batch-fn batch)
                {}))))

(defrecord ResolveContextStoreAdapter []
  p/ContextStore
  (put-batch! [_ batch]
    (do-put-batch! batch)))

(defn ->resolve-context-store-adapter []
  (->ResolveContextStoreAdapter))

;; =============================================================================
;; KG gather adapter
;; =============================================================================

(defn- do-gather-kg
  [ids scope]
  (r/rescue {:nodes #{} :edges []}
            (when (seq ids)
              (when-let [gather-fn (:ok (resolve-api!
                                         'hive-knowledge.agent.reconstruction/gather-kg-context))]
                (gather-fn (vec (distinct ids)) scope)))))

(defrecord ResolveKgGatherAdapter []
  p/KgGather
  (gather [_ ids scope]
    (do-gather-kg ids scope)))

(defn ->resolve-kg-gather-adapter []
  (->ResolveKgGatherAdapter))

;; =============================================================================
;; KgFacade adapter — single seam to FOSS hive-mcp KG store
;; =============================================================================

(defn- do-get-entry
  "Read the task through the kanban port (hive-knowledge.kanban.read), in
   store-entry shape. Returns the entry map or nil. Never throws; a read with
   no provider is counted there."
  [entry-id]
  (r/guard Throwable nil
           (kanban-read/task-entry entry-id)))

(defrecord ResolveKgFacadeAdapter []
  p/KgFacade
  (get-entry [_ entry-id]
    (do-get-entry entry-id)))

(defn ->resolve-kg-facade-adapter []
  (->ResolveKgFacadeAdapter))

;; =============================================================================
;; Convenience: default adapter bundle
;; =============================================================================

(defn default-ports
  "Build the default port bundle backed by `requiring-resolve` adapters.
   Returns {:memory-search :enrichment :context-store :kg-gather :kg-facade}."
  ([] (default-ports {}))
  ([{:keys [max-memory-results enrichment-budget]}]
   {:memory-search (->resolve-search-adapter (or max-memory-results
                                                 default-max-memory-results))
    :enrichment    (->resolve-enrichment-adapter (or enrichment-budget
                                                     default-max-output-chars))
    :context-store (->resolve-context-store-adapter)
    :kg-gather     (->resolve-kg-gather-adapter)
    :kg-facade     (->resolve-kg-facade-adapter)}))

;; =============================================================================
;; Contracts
;; =============================================================================

(defn- port-of
  "Schema: a value satisfying `protocol`."
  [protocol label]
  [:fn {:error/message (str "should satisfy " label)} #(satisfies? protocol %)])

(def ^:private SearchPort  (port-of p/MemorySearch "MemorySearch"))
(def ^:private EnrichPort  (port-of p/EnrichmentService "EnrichmentService"))
(def ^:private StorePort   (port-of p/ContextStore "ContextStore"))
(def ^:private GatherPort  (port-of p/KgGather "KgGather"))
(def ^:private FacadePort  (port-of p/KgFacade "KgFacade"))

(m/=> ->resolve-search-adapter
      [:function [:=> [:cat] SearchPort] [:=> [:cat [:maybe pos-int?]] SearchPort]])

(m/=> ->resolve-enrichment-adapter
      [:function [:=> [:cat] EnrichPort] [:=> [:cat [:maybe pos-int?]] EnrichPort]])

(m/=> ->resolve-context-store-adapter [:=> [:cat] StorePort])

(m/=> ->resolve-kg-gather-adapter [:=> [:cat] GatherPort])

(m/=> ->resolve-kg-facade-adapter [:=> [:cat] FacadePort])

(m/=> default-ports
      [:function
       [:=> [:cat] ks/FullPorts]
       [:=> [:cat [:maybe [:map [:max-memory-results {:optional true} [:maybe pos-int?]]
                           [:enrichment-budget {:optional true} [:maybe pos-int?]]]]]
        ks/FullPorts]])
