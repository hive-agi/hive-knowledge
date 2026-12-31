;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.tools.handlers
  "Dispatch handlers for the knowledge tool — resolve / navigate /
   impact / codebase-map.

   IO Sandwich: each handler resolves LSP data (IO), computes metrics
   from pure calculations, optionally enriches with KG context, and
   assembles the final MCP text-result."
  (:require [hive-knowledge.lsp-inference.core :as lsp-core]
            [hive-knowledge.lsp-inference.graph :as graph]
            [hive-knowledge.lsp-inference.impact :as impact]
            [hive-knowledge.lsp-inference.navigate :as nav]
            [hive-knowledge.lsp-inference.tools.kg-layer :as kg]
            [hive-knowledge.lsp-inference.tools.analytics :as analytics]
            [clojure.string :as str]
            [malli.core :as m]))

;; =============================================================================
;; Pure resolvers
;; =============================================================================

(defn- resolve-symbol
  "Resolve a symbol query against var-defs. Pure calculation.
   Returns exact match map or {:resolved nil :candidates [...]}."
  [var-defs query]
  (let [[ns-filter sym-name] (kg/parse-qualified-name query)
        vd (kg/find-var-def var-defs sym-name ns-filter)]
    (if vd
      {:resolved-path (kg/file-uri->path (str (:file vd)))
       :line          (:row vd)
       :namespace     (str (:ns vd))
       :symbol        (str (:name vd))
       :arglists      (:arglists vd)
       :private?      (:private? vd)
       :macro?        (:macro? vd)}
      ;; Fuzzy match fallback
      (let [matches (->> var-defs
                         (filter #(str/includes? (str (:name %)) (str query)))
                         (take 10)
                         (mapv (fn [vd]
                                 {:namespace (str (:ns vd))
                                  :symbol    (str (:name vd))
                                  :file      (kg/file-uri->path (str (:file vd)))
                                  :line      (:row vd)})))]
        {:resolved   nil
         :candidates matches
         :message    (str "No exact match for '" query "'. "
                          (count matches) " fuzzy matches.")}))))

(defn- resolve-namespace
  "Resolve a namespace query against var-defs. Pure calculation."
  [var-defs query]
  (let [vds       (kg/find-var-defs-in-ns var-defs query)
        file-path (kg/ns->file-path var-defs query)]
    {:namespace     (str query)
     :resolved-path file-path
     :var-count     (count vds)
     :var-defs      (mapv kg/var-def->summary vds)}))

(defn- resolve-file
  "Resolve a file path query against var-defs. Pure calculation."
  [var-defs query]
  (let [normalized (kg/file-uri->path (str query))
        matching   (->> var-defs
                        (filter #(str/ends-with?
                                  (kg/file-uri->path (str (:file %)))
                                  normalized))
                        vec)]
    {:resolved-path normalized
     :namespace     (some-> matching first :ns str)
     :var-count     (count matching)
     :var-defs      (mapv kg/var-def->summary matching)}))

;; =============================================================================
;; IO boundary handlers
;; =============================================================================

(defn handle-resolve
  "Smart path/symbol/namespace resolution.
   IO sandwich: resolves lsp-data once, delegates to pure resolvers."
  [{:keys [query type scope]}]
  (let [resolve-type   (or type "symbol")
        project-params {:project-id (or scope "hive-mcp")}
        lsp-data       (lsp-core/resolve-lsp-data project-params)]
    (if (:error lsp-data)
      (kg/error-result (:error lsp-data))
      (case resolve-type
        "symbol"    (kg/text-result (resolve-symbol (:var-defs lsp-data) query))
        "namespace" (kg/text-result (resolve-namespace (:var-defs lsp-data) query))
        "file"      (kg/text-result (resolve-file (:var-defs lsp-data) query))
        (kg/error-result (str "Unknown resolve type: " resolve-type
                              ". Use 'symbol', 'namespace', or 'file'."))))))

(defn handle-navigate
  "Find where a symbol is defined and used.
   IO Sandwich: resolve (IO) → compute (pure) → enrich (IO) → assemble (pure)."
  [{:keys [symbol scope] :as params}]
  (let [resolved (nav/resolve-navigate-data params)]
    (if (:error resolved)
      (kg/error-result (:error resolved))
      (let [graph-data   (nav/compute-navigate-graph
                          {:call-graph (:call-graph (:lsp-data resolved))
                           :vd         (:vd resolved)})
            context-data (nav/enrich-navigate-context
                          {:vd (:vd resolved) :scope scope})]
        (kg/text-result
         (nav/assemble-navigate-result
          {:symbol       symbol
           :vd           (:vd resolved)
           :graph-data   graph-data
           :context-data context-data}))))))

(defn handle-impact
  "Impact analysis for a function/namespace change.
   IO Sandwich: resolve (IO) → compute (pure) → enrich (IO) → assemble (pure)."
  [{:keys [target scope] :as params}]
  (let [resolved (impact/resolve-impact-data params)]
    (if (:error resolved)
      (kg/error-result (:error resolved))
      (let [metrics (impact/compute-impact-metrics resolved)
            context (impact/enrich-impact-context {:vd (:vd resolved) :scope scope})]
        (kg/text-result
         (impact/assemble-impact-result
          {:target         target
           :vd             (:vd resolved)
           :direct-callers (:direct-callers resolved)
           :metrics        metrics
           :context        context}))))))

(defn handle-codebase-map
  "Structural overview of a project/namespace.
   L1: var-defs + ns-graph grouped by namespace
   L2: All graph.clj inferences (fan, cycles, purity, dead-code)"
  [{:keys [scope namespace]}]
  (let [project-params {:project-id (or scope "hive-mcp")}
        lsp-data       (lsp-core/resolve-lsp-data project-params)]
    (if (:error lsp-data)
      (kg/error-result (:error lsp-data))
      (let [var-defs   (if namespace
                         (kg/find-var-defs-in-ns (:var-defs lsp-data) namespace)
                         (:var-defs lsp-data))
            call-graph (:call-graph lsp-data)
            cbase      (graph/codebase-map var-defs)
            fm         (graph/compute-fan-metrics call-graph)
            classified (graph/classify-fan-metrics fm)
            purity     (graph/classify-purity call-graph var-defs)
            dead-code  (graph/detect-dead-code var-defs call-graph)
            cycles     (graph/detect-namespace-cycles (:ns-graph lsp-data))
            enriched   (graph/overlay-metrics cbase var-defs classified purity dead-code)
            ns-stats   (analytics/aggregate-ns-stats var-defs fm purity)]
        (kg/text-result {:namespaces      ns-stats
                         :hotspots        (:hotspots classified)
                         :cycles          (:cycles cycles)
                         :dead-code-count (:dead-count dead-code)
                         :summary         (:summary enriched)})))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; Handlers consume the MCP params map and always answer the MCP envelope map
;; produced by kg/text-result or kg/error-result. Keys beyond the ones named
;; are forwarded untouched.
(def ^:private HandlerParams [:map-of :keyword :any])

(m/=> handle-resolve      [:=> [:cat HandlerParams] :map])
(m/=> handle-navigate     [:=> [:cat HandlerParams] :map])
(m/=> handle-impact       [:=> [:cat HandlerParams] :map])
(m/=> handle-codebase-map [:=> [:cat HandlerParams] :map])
