;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.core
  "Orchestration layer for LSP static-analysis inferences.

   Bridges lsp-mcp raw data (via requiring-resolve) to hive-knowledge
   inference functions, with optional persistence to hive-mcp KG/memory.

   Registry keys: :la/* (lsp-analysis)
   Categories: :protocol, :fan, :cycles, :dead-code, :purity, :layering"
  (:require [hive-knowledge.lsp-inference.graph :as graph]
            [hive-knowledge.lsp-inference.persist :as persist]
            [hive-system.fs.core :as fs]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; LSP Data Resolution (requiring-resolve bridge to lsp-mcp)
;; =============================================================================

(defn- resolve-project-dir
  "Resolve project-id to its absolute directory.
   Railway-safe: tries candidates in order via fs/resolve-first-dir.
   1. Fast path: project-id is already an absolute directory path
   2. HCR tree lookup by project-id
   3. HIVE_ROOT/<project-id> convention"
  [project-id]
  (let [hcr-path   (when-let [query-fn (try-resolve 'hive-mcp.project.tree/query-project-by-id)]
                     (:project/path (query-fn project-id)))
        hive-root  (or (System/getenv "HIVE_ROOT")
                       (str (System/getProperty "user.home") "/PP/hive"))
        result     (fs/resolve-first-dir
                     [(when (and (string? project-id)
                                 (:ok (fs/absolute-dir? project-id)))
                        project-id)
                      hcr-path
                      (str hive-root "/" project-id)
                      (str hive-root "/" project-id "-gitea")])]
    (if (r/ok? result)
      (:ok result)
      (do (log/debug "resolve-project-dir: no match for" project-id
                     (:tried (dissoc result :error)))
          nil))))

(defn resolve-lsp-data
  "Fetch raw analysis data from lsp-mcp via requiring-resolve.

   Resolves:
   - lsp-mcp.analysis/analyze-project!  → raw analysis map
   - lsp-mcp.analysis/extract-var-definitions
   - lsp-mcp.analysis/extract-call-graph
   - lsp-mcp.analysis/extract-namespace-graph

   Input:  {:project-root str} or {:project-id str}
   Output: {:var-defs vec, :call-graph vec, :ns-graph vec}
           or structured error map {:error kw :fix kw :command str :hint str :message str}."
  [{:keys [project-root project-id]}]
  (let [analyze!    (try-resolve 'lsp-mcp.analysis/analyze-project!)
        extract-vd  (try-resolve 'lsp-mcp.analysis/extract-var-definitions)
        extract-cg  (try-resolve 'lsp-mcp.analysis/extract-call-graph)
        extract-ng  (try-resolve 'lsp-mcp.analysis/extract-namespace-graph)]
    (if (and analyze! extract-vd extract-cg extract-ng)
      (try
        (let [raw-result (analyze! (or project-root
                                       (resolve-project-dir project-id)))
              ;; analyze-project! returns a rescue result {:ok ...} on success.
              ;; Unwrap :ok so downstream shape checks see the analysis map directly.
              analysis   (or (:ok raw-result) raw-result)
              _         (when (:error analysis)
                          ;; Propagate structured error maps from analysis layer
                          (if (keyword? (:error analysis))
                            ;; Structured error from analysis — propagate as-is
                            (throw (ex-info (or (:message analysis)
                                                (str "Analysis failed: " (:error analysis)))
                                            analysis))
                            ;; Legacy string error — wrap
                            (throw (ex-info (str "Analysis failed: " (:error analysis))
                                            {:error   :analysis/unknown
                                             :message (str (:error analysis))}))))]
          (if (:pre-extracted analysis)
            ;; Sidecar pre-extracted shape — values already extracted, use directly.
            (let [dep-graph (:dep-graph analysis)]
              {:var-defs   (or (:var-defs analysis) [])
               :call-graph (or (:call-graph analysis) [])
               :ns-graph   (if dep-graph (extract-ng dep-graph) [])})
            ;; In-process clojure-lsp.api/dump shape — needs extraction.
            (let [raw       (:analysis analysis analysis)
                  dep-graph (:dep-graph analysis)]
              {:var-defs   (extract-vd raw)
               :call-graph (extract-cg raw)
               :ns-graph   (if dep-graph (extract-ng dep-graph) [])})))
        (catch clojure.lang.ExceptionInfo ei
          ;; Structured error — propagate the ex-data directly
          (let [data (ex-data ei)]
            (log/error "Failed to resolve LSP data:" (ex-message ei))
            (if (:fix data)
              data  ;; Already structured, pass through
              {:error   (or (:error data) :analysis/unknown)
               :fix     :check-logs
               :hint    "Check LSP sidecar logs and clojure-lsp status"
               :message (ex-message ei)})))
        (catch Exception e
          (log/error "Failed to resolve LSP data:" (ex-message e))
          {:error   :analysis/unknown
           :fix     :check-logs
           :hint    "Unexpected error during analysis. Check logs."
           :message (ex-message e)}))
      {:error   :analysis/lsp-unavailable
       :fix     :add-dependency
       :hint    "Add lsp-mcp to classpath or start the Docker sidecar"
       :command "docker compose up -d lsp-sidecar"
       :message "lsp-mcp analysis functions not available on classpath"})))

;; =============================================================================
;; Inference Runners (pure — no persistence)
;; =============================================================================

(def ^:private all-categories
  "All inference categories."
  #{:protocol :fan :cycles :dead-code :purity :layering})

(defn- run-category
  "Run a single inference category. Returns [category result] or nil."
  [category {:keys [var-defs call-graph ns-graph]} opts]
  (try
    (case category
      :protocol  [:protocol-graph (graph/protocol-implementation-graph var-defs)]
      :fan       (let [metrics    (graph/compute-fan-metrics call-graph)
                       classified (graph/classify-fan-metrics
                                   metrics
                                   :hub-threshold     (get opts :hub-threshold 5)
                                   :complex-threshold (get opts :complex-threshold 8))]
                   [:fan-metrics (assoc classified :raw-metrics metrics)])
      :cycles    [:cycles (graph/detect-namespace-cycles ns-graph)]
      :dead-code [:dead-code (graph/detect-dead-code
                              var-defs call-graph
                              :exclude-ns (get opts :exclude-ns #{}))]
      :purity    [:purity (graph/classify-purity
                           call-graph var-defs
                           :extra-sinks (get opts :extra-sinks #{}))]
      :layering  [:layering (graph/validate-layering
                             ns-graph (get opts :layering-rules []))]
      nil)
    (catch Exception e
      (log/error "Inference category" category "failed:" (ex-message e))
      nil)))

(defn run-inferences
  "Run selected inference categories on LSP data. Pure computation — no persistence.

   Input:  {:var-defs vec, :call-graph vec, :ns-graph vec}
           opts: {:categories #{kw}  — subset of all-categories (default: all)
                  :hub-threshold N, :complex-threshold N,
                  :exclude-ns #{sym}, :extra-sinks #{str},
                  :layering-rules [{:name str :higher regex :lower regex}]}
   Output: {:protocol-graph <...>, :fan-metrics <...>, :cycles <...>,
            :dead-code <...>, :purity <...>, :layering <...>}"
  [lsp-data & {:keys [categories] :or {categories all-categories} :as opts}]
  (let [cats (if (seq categories) categories all-categories)]
    (->> cats
         (keep #(run-category % lsp-data opts))
         (into {}))))

;; =============================================================================
;; Full Pipeline (fetch → infer → persist)
;; =============================================================================

(defn analyze-and-infer!
  "Full pipeline: fetch LSP data → run inferences → persist to KG/memory.

   Input:  {:project-root str} or {:project-id str}
           opts: same as run-inferences + {:persist? bool (default true)}
   Output: {:data <inference-results>, :sync <persist-results>, :errors [str]}"
  [{:keys [project-root project-id] :as params}
   & {:keys [persist?] :or {persist? true} :as opts}]
  (let [pid       (or project-id
                      (when project-root
                        (.getName (java.io.File. ^String project-root))))
        lsp-data  (resolve-lsp-data params)]
    (if (:error lsp-data)
      {:data nil :sync nil :errors [(:error lsp-data)]}
      (let [results (run-inferences lsp-data opts)
            sync    (when persist?
                      (persist/sync-all! results pid))]
        {:data   results
         :sync   sync
         :errors []}))))

;; =============================================================================
;; Registry Wrappers (keyed-map interface for extension registry)
;; =============================================================================

(defn protocol-graph
  "Registry wrapper for protocol inference. :la/proto

   Input:  {:project-root str} or {:project-id str}
   Output: protocol-implementation-graph result"
  [{:keys [] :as params}]
  (let [lsp-data (resolve-lsp-data params)]
    (if (:error lsp-data)
      lsp-data
      (graph/protocol-implementation-graph (:var-defs lsp-data)))))

(defn fan-metrics
  "Registry wrapper for fan analysis. :la/fan

   Input:  {:project-root str, :hub-threshold N, :complex-threshold N}
   Output: classify-fan-metrics result with :raw-metrics"
  [{:keys [hub-threshold complex-threshold]
    :or   {hub-threshold 5 complex-threshold 8}
    :as   params}]
  (let [lsp-data (resolve-lsp-data params)]
    (if (:error lsp-data)
      lsp-data
      (let [metrics    (graph/compute-fan-metrics (:call-graph lsp-data))
            classified (graph/classify-fan-metrics
                        metrics
                        :hub-threshold hub-threshold
                        :complex-threshold complex-threshold)]
        (assoc classified :raw-metrics metrics)))))

(defn cycles
  "Registry wrapper for cycle detection. :la/cycles

   Input:  {:project-root str}
   Output: detect-namespace-cycles result"
  [{:keys [] :as params}]
  (let [lsp-data (resolve-lsp-data params)]
    (if (:error lsp-data)
      lsp-data
      (graph/detect-namespace-cycles (:ns-graph lsp-data)))))

(defn dead-code
  "Registry wrapper for dead code detection. :la/dead

   Input:  {:project-root str, :exclude-ns #{sym}}
   Output: detect-dead-code result"
  [{:keys [exclude-ns]
    :or   {exclude-ns #{}}
    :as   params}]
  (let [lsp-data (resolve-lsp-data params)]
    (if (:error lsp-data)
      lsp-data
      (graph/detect-dead-code (:var-defs lsp-data) (:call-graph lsp-data)
                              :exclude-ns exclude-ns))))

(defn purity
  "Registry wrapper for purity classification. :la/purity

   Input:  {:project-root str, :extra-sinks #{str}}
   Output: classify-purity result"
  [{:keys [extra-sinks]
    :or   {extra-sinks #{}}
    :as   params}]
  (let [lsp-data (resolve-lsp-data params)]
    (if (:error lsp-data)
      lsp-data
      (graph/classify-purity (:call-graph lsp-data) (:var-defs lsp-data)
                             :extra-sinks extra-sinks))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private ProjectParams
  "Input to data-fetching fns: a map with :project-root (absolute dir) or
   :project-id (resolved through HCR). Extra keys are allowed and ignored."
  [:map
   [:project-root {:optional true} [:maybe :string]]
   [:project-id   {:optional true} [:maybe :string]]])

(def ^:private LspData
  "Success shape of resolve-lsp-data: the three extraction vectors."
  [:map
   [:var-defs   [:sequential :map]]
   [:call-graph [:sequential :map]]
   [:ns-graph   [:sequential :map]]])

(def ^:private AnalysisError
  "Structured failure map returned by resolve-lsp-data and the registry
   wrappers. `:error` is a keyword; `:fix`, `:hint`, `:message` describe how
   to recover; `:command` is an optional shell command."
  [:map
   [:error   :keyword]
   [:fix     {:optional true} :keyword]
   [:hint    {:optional true} [:maybe :string]]
   [:command {:optional true} [:maybe :string]]
   [:message {:optional true} [:maybe :string]]])

(def ^:private InferenceDataOrError
  "resolve-lsp-data: LspData on success, AnalysisError on failure."
  [:or LspData AnalysisError])

(def ^:private Category
  [:enum :protocol :fan :cycles :dead-code :purity :layering])

(def ^:private InferenceResults
  "Map of category-derived key -> that inference's result map. Keys present
   only for categories that ran successfully."
  [:map-of [:enum :protocol-graph :fan-metrics :cycles :dead-code :purity :layering] :map])

(def ^:private InferenceOpts
  [:map
   [:categories        {:optional true} [:maybe [:sequential Category]]]
   [:hub-threshold     {:optional true} nat-int?]
   [:complex-threshold {:optional true} nat-int?]
   [:exclude-ns        {:optional true} [:set simple-symbol?]]
   [:extra-sinks       {:optional true} [:set :string]]
   [:layering-rules    {:optional true} [:sequential :map]]])

(def ^:private PipelineResult
  [:map
   [:data   [:maybe InferenceResults]]
   [:sync   :any]
   [:errors [:sequential :any]]])

(m/=> resolve-lsp-data [:=> [:cat ProjectParams] InferenceDataOrError])

(m/=> run-inferences
      [:function
       [:=> [:cat LspData [:* :any]] InferenceResults]])

(m/=> analyze-and-infer!
      [:function
       [:=> [:cat ProjectParams [:* :any]] PipelineResult]])

(m/=> protocol-graph [:=> [:cat ProjectParams] :map])
(m/=> fan-metrics    [:=> [:cat ProjectParams] :map])
(m/=> cycles         [:=> [:cat ProjectParams] :map])
(m/=> dead-code      [:=> [:cat ProjectParams] :map])
(m/=> purity         [:=> [:cat ProjectParams] :map])
