;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.tools
  "Code supertool — intelligent code operations via command dispatch.

   Composes: structural analysis (rewrite-clj), vector search (Proximum),
   file provenance (KG), and text grep into a single composed tool tree.

   Follows the same supertool pattern as `knowledge`, `kg`, `agent`, etc.
   Plugs as IAddon lego brick — zero modifications to basic-tools-mcp.

   Commands:
     smart-read      — enriched file read with outline + provenance + context
     search          — unified multi-source code search pipeline
     semantic-glob   — vector file search by natural language
     structural-grep — rewrite-clj structural form search
     help            — list available commands"
  (:require [hive-knowledge.basic-tools.smart :as smart]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Bridge Helpers
;; =============================================================================

(defn- to-json
  "Serialize data to JSON string. Falls back to pr-str."
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn- text-result
  "Wrap text as MCP content item."
  [text]
  {:type "text" :text (str text)})

(defn- error-result
  "Wrap error message as MCP content item."
  [msg]
  {:type "text" :text (to-json {:error msg})})

;; =============================================================================
;; Command Handlers
;; =============================================================================

(defn- handle-smart-read
  "Enriched file read with outline, provenance, and KG context.
   Supercharges read_file with structural + temporal intelligence."
  [{:keys [path] :as params}]
  (if-not path
    (error-result "Provide 'path' to read")
    (try
      (text-result (smart/smart-read-file params))
      (catch Exception e
        (error-result (str "smart-read failed: " (.getMessage e)))))))

(defn- handle-search
  "Unified multi-source code search pipeline.
   Merges: semantic vectors, symbol resolution, structural analysis,
   text grep, KG context. Results deduplicated and ranked."
  [{:keys [query] :as params}]
  (if-not query
    (error-result "Provide 'query' for code search")
    (try
      (text-result (smart/code-search params))
      (catch Exception e
        (error-result (str "search failed: " (.getMessage e)))))))

(defn- handle-semantic-glob
  "Vector file search by natural language query.
   Returns file paths ranked by semantic similarity."
  [{:keys [query] :as params}]
  (if-not query
    (error-result "Provide 'query' for semantic glob")
    (try
      (text-result (or (smart/semantic-glob params) "No matches found"))
      (catch Exception e
        (error-result (str "semantic-glob failed: " (.getMessage e)))))))

(defn- handle-structural-grep
  "Structural form search via rewrite-clj analysis.
   Find forms by type, arity, nesting depth, docstring presence, etc."
  [params]
  (try
    (text-result (or (smart/structural-grep params) "No matches found"))
    (catch Exception e
      (error-result (str "structural-grep failed: " (.getMessage e))))))

;; =============================================================================
;; Command Dispatch
;; =============================================================================

(def ^:private integer-params
  "Params that must be coerced to integers from MCP JSON strings."
  #{:offset :limit :min_arity :min_nesting :max_lines})

(defn- coerce-int
  "Parse string to int, passthrough numbers, nil otherwise."
  [v]
  (cond
    (integer? v) v
    (string? v)  (rescue nil
                   (Integer/parseInt v))
    :else        nil))

(defn- normalize-params
  "Coerce string keys to keywords and integer params to ints.
   MCP sends JSON with string keys; internal callers may use keyword keys."
  [m]
  (into {}
        (map (fn [[k v]]
               (let [kw (if (string? k) (keyword k) k)]
                 [kw (if (contains? integer-params kw)
                       (coerce-int v)
                       v)])))
        m))

(def ^:private handlers
  {"smart-read"      handle-smart-read
   "search"          handle-search
   "semantic-glob"   handle-semantic-glob
   "structural-grep" handle-structural-grep})

(def ^:private help-text
  {:commands     (vec (sort (keys handlers)))
   :description  "Intelligent code operations: smart file reading, semantic search, structural grep"
   :usage        {"smart-read"      "Enriched file read with outline + provenance + KG context. Params: path, offset, limit, compression, max_lines"
                  "search"          "Unified code search (semantic + symbol + structural + text + KG). Params: query, scope, path, namespace, type, limit"
                  "semantic-glob"   "Vector file search by natural language. Params: query, path, limit"
                  "structural-grep" "Find forms by structural properties (rewrite-clj). Params: path, include, form_type, min_arity, min_nesting, has_docstring, private, name_pattern"}})

(defn handle-code
  "Dispatch handler for code supertool commands.
   Normalizes string keys to keywords for MCP compatibility."
  [raw-params]
  (let [{:keys [command] :as params} (normalize-params raw-params)]
    (if (= (str command) "help")
      {:content [(text-result (to-json help-text))]}
      (if-let [handler (get handlers (str command))]
        (try
          (let [result (handler params)]
            (if (map? result)
              {:content [result]}
              {:content [(text-result result)]}))
          (catch Exception e
            (log/error "code:" command "failed:" (ex-message e))
            {:content [(error-result (str command " failed: " (ex-message e)))]
             :isError true}))
        {:content [(error-result (str "Unknown command: " command
                                      ". Available: " (str/join ", " (sort (keys handlers)))))]
         :isError true}))))

;; =============================================================================
;; Tool Definition (IAddon contract — single composed supertool)
;; =============================================================================

(def tool-def
  {:name        "code"
   :description (str "Intelligent code operations: smart-read (enriched file read), "
                     "search (unified multi-source code search), "
                     "semantic-glob (vector file search), "
                     "structural-grep (rewrite-clj form search). "
                     "Use command='help' to list all.")
   :inputSchema {:type       "object"
                 :properties {"command"       {:type        "string"
                                               :enum        ["smart-read" "search" "semantic-glob"
                                                             "structural-grep" "help"]
                                               :description "Code operation to perform"}
                              ;; smart-read params
                              "path"          {:type "string"
                                               :description "File path (for smart-read) or directory (for search, grep)"}
                              "offset"        {:type "integer"
                                               :description "Line offset for smart-read (default: 0)"}
                              "limit"         {:type "integer"
                                               :description "Max lines (smart-read) or max results (search, glob)"}
                              "compression"   {:type "string"
                                               :enum ["none" "minimal" "aggressive" "auto"]
                                               :description "Compression level for smart-read (default: auto)"}
                              "max_lines"     {:type "integer"
                                               :description "Hard line budget after compression (for smart-read)"}
                              ;; search params
                              "query"         {:type "string"
                                               :description "Search query — natural language or symbol name (for search, semantic-glob)"}
                              "scope"         {:type "string"
                                               :description "Project scope filter (for search)"}
                              "namespace"     {:type "string"
                                               :description "Namespace filter (for search)"}
                              "type"          {:type "string"
                                               :enum ["all" "text" "structural" "semantic" "symbol"]
                                               :description "Search type (for search, default: all)"}
                              ;; structural-grep params
                              "include"       {:type "string"
                                               :description "File glob pattern (for structural-grep, default: *.clj)"}
                              "form_type"     {:type "string"
                                               :description "Form type: defn, def, defprotocol, etc. (for structural-grep)"}
                              "min_arity"     {:type "integer"
                                               :description "Minimum arity (for structural-grep)"}
                              "min_nesting"   {:type "integer"
                                               :description "Minimum nesting depth (for structural-grep)"}
                              "has_docstring"  {:type "boolean"
                                                :description "Filter by docstring presence (for structural-grep)"}
                              "private"       {:type "boolean"
                                               :description "Filter by visibility (for structural-grep)"}
                              "name_pattern"  {:type "string"
                                               :description "Regex for form name (for structural-grep)"}}
                 :required   ["command"]}
   :handler     handle-code})

(def tool-defs
  "All code tool definitions for IAddon registration.
   Single composed supertool with command dispatch."
  [tool-def])

(m/=> handle-code
      [:=> [:cat [:map-of [:or :string :keyword] :any]]
       [:map [:content [:vector [:map [:type [:= "text"]] [:text :string]]]]
        [:isError {:optional true} [:= true]]]])

