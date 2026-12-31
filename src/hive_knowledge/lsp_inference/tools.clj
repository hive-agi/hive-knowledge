;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.tools
  "MCP tool facade for intelligent code operations (the `knowledge` tool).

   Original tools.clj (617 LOC) decomposed by SLAP (refactor plan P0
   hotspot 12) into:

     tools.kg_layer   — L1 pure resolvers + L3 KG/memory enrichment +
                        MCP envelope helpers (try-resolve, to-json,
                        text-result, error-result, find-var-def, etc.)
     tools.analytics  — L1+L2 calculations: transitive-callers,
                        classify-symbol, aggregate-ns-stats
     tools.handlers   — resolve / navigate / impact / codebase-map
                        (IO sandwich dispatch)
     tools.structural — L1.5 structural analysis handlers:
                        outline / extract / search-forms

   This façade owns command dispatch + help text + the IAddon contract.

   Composes three layers:
   L1 Deterministic: LSP symbol locations, call hierarchies (exact, cached)
   L2 Structural:    Fan metrics, cycles, purity, dead code (pure computation)
   L3 Probabilistic: KG edges, memory context (structural, lower confidence)"
  (:require [hive-knowledge.lsp-inference.tools.kg-layer :as kg]
            [hive-knowledge.lsp-inference.tools.handlers :as h]
            [hive-knowledge.lsp-inference.tools.structural :as s]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [malli.core :as m]))

;; =============================================================================
;; Command Dispatch
;; =============================================================================

(defn- normalize-params
  "Coerce string keys to keywords. MCP sends JSON with string keys;
   internal callers may use keyword keys. Handles both."
  [m]
  (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m))

(def ^:private handlers
  {"resolve"      h/handle-resolve
   "navigate"     h/handle-navigate
   "impact"       h/handle-impact
   "overview"     h/handle-codebase-map
   ;; L1.5 structural commands (rewrite-clj)
   "outline"      s/handle-outline
   "extract"      s/handle-extract
   "search-forms" s/handle-search-forms})

(def ^:private help-text
  {:commands    (vec (sort (keys handlers)))
   :description "Intelligent code operations composing LSP analysis + graph inference + structural analysis + KG context"
   :usage       {"resolve"           "Smart symbol/namespace/file resolution. Params: query, type (symbol|namespace|file), scope"
                 "navigate"          "Find definition + callers + callees + fan metrics + KG context. Params: symbol, ns, scope"
                 "impact"            "Change impact analysis: transitive callers, fan classification, protocol impls. Params: target, scope, depth"
                 "overview"          "Structural summary: namespace stats, hotspots, cycles, dead code, purity. Params: scope, namespace"
                 "outline"           "L1.5: File structural outline — all forms with types, arities, docstrings, complexity. Params: file or namespace, scope"
                 "extract"           "L1.5: Extract complete form body by name or line. Params: file, name or line, scope"
                 "search-forms"      "L1.5: Find forms matching structural criteria. Params: file or scope, form-type, min-arity, min-nesting, has-docstring, private, name-pattern"}})

(defn handle-knowledge
  "Dispatch handler for knowledge tool commands.
   Normalizes string keys to keywords for MCP compatibility."
  [raw-params]
  (let [{:keys [command] :as params} (normalize-params raw-params)]
    (if (= command "help")
      (kg/text-result help-text)
      (if-let [handler (get handlers (name command))]
        (try
          (handler params)
          (catch Exception e
            (log/error "knowledge:" command "failed:" (ex-message e))
            (kg/error-result (str (name command) " failed: " (ex-message e)))))
        (kg/error-result (str "Unknown command: " command
                              ". Available: " (str/join ", " (sort (keys handlers)))))))))

;; =============================================================================
;; Contracts
;; =============================================================================

(m/=> handle-knowledge [:=> [:cat :map] :map])

;; =============================================================================
;; Tool Definition (IAddon contract)
;; =============================================================================

(def tool-def
  {:name        "knowledge"
   :description (str "Intelligent code operations: navigate, impact, overview, resolve "
                     "(L1 LSP + L2 graph inference + L3 KG context), "
                     "outline, extract, search-forms (L1.5 structural analysis via rewrite-clj). "
                     "For surgical form-level edits/queries, use the top-level codebase-map tool. "
                     "Use command='help' to list all.")
   :inputSchema {:type       "object"
                 :properties {"command"       {:type        "string"
                                               :enum        ["resolve" "navigate" "impact" "overview"
                                                             "outline" "extract" "search-forms" "help"]
                                               :description "Knowledge operation to perform"}
                              "query"         {:type        "string"
                                               :description "Symbol name, namespace, or file path (for resolve)"}
                              "type"          {:type        "string"
                                               :enum        ["symbol" "namespace" "file"]
                                               :description "Resolution type (for resolve, default: symbol)"}
                              "symbol"        {:type        "string"
                                               :description "Symbol name to navigate (for navigate)"}
                              "ns"            {:type        "string"
                                               :description "Namespace filter (for navigate)"}
                              "target"        {:type        "string"
                                               :description "Function or ns/function to analyze impact (for impact)"}
                              "scope"         {:type        "string"
                                               :description "Project scope, e.g. 'hive-mcp' (default: hive-mcp)"}
                              "depth"         {:type        "integer"
                                               :description "Traversal depth for impact analysis (default: 2)"}
                              "namespace"     {:type        "string"
                                               :description "Namespace prefix filter (for overview, outline)"}
                              ;; L1.5 structural params
                              "file"          {:type        "string"
                                               :description "File path for structural analysis (outline, extract, search-forms)"}
                              "name"          {:type        "string"
                                               :description "Form name to extract (for extract)"}
                              "line"          {:type        "integer"
                                               :description "Line number for form extraction (for extract)"}
                              "form-type"     {:type        "string"
                                               :description "Form type filter: defn, def, defprotocol, etc. (for search-forms)"}
                              "min-arity"     {:type        "integer"
                                               :description "Minimum arity filter (for search-forms)"}
                              "min-nesting"   {:type        "integer"
                                               :description "Minimum nesting depth filter (for search-forms)"}
                              "has-docstring" {:type        "boolean"
                                               :description "Filter for documented forms (for search-forms)"}
                              "private"       {:type        "boolean"
                                               :description "Filter for private forms (for search-forms)"}
                              "name-pattern"  {:type        "string"
                                               :description "Regex pattern for form name matching (for search-forms)"}}
                 :required   ["command"]}
   :handler     handle-knowledge})

(def tool-defs
  "All knowledge tool definitions for IAddon registration."
  [tool-def])
