;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.tools
  "MCP supertool 'enrich' command — adapter for the enrichment pipeline.

   Follows the exact pattern of basic_tools/tools.clj:
   - normalize-params with integer coercion
   - handle-enrich dispatches to envelope/enrich!
   - tool-def with inputSchema for MCP
   - tool-defs vector for IAddon registration"
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-knowledge.enrichment.envelope :as envelope]
            [hive-dsl.result :as r]
            [clojure.string :as str]
            [malli.core :as m]
            [taoensso.timbre :as log]))

;; =============================================================================
;; Bridge Helpers
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ns/dependency-unavailable {:symbol sym})))

(defn- to-json
  "Serialize data to JSON string. Falls back to pr-str."
  [data]
  (if-let [write-str (:ok (resolve-api! 'clojure.data.json/write-str))]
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
;; Param Normalization
;; =============================================================================

(def ^:private integer-params
  "Params that must be coerced to integers from MCP JSON strings."
  #{:budget})

(defn- coerce-int
  "Parse string to int, passthrough numbers, nil otherwise."
  [v]
  (cond
    (integer? v) v
    (string? v)  (r/guard Exception nil (Integer/parseInt v))
    :else        nil))

(defn- normalize-params
  "Coerce string keys to keywords and integer params to ints."
  [m]
  (into {}
        (map (fn [[k v]]
               (let [kw (if (string? k) (keyword k) k)]
                 [kw (if (contains? integer-params kw)
                       (coerce-int v)
                       v)])))
        m))

(defn- parse-paths
  "Parse paths parameter: string (comma-separated) or vector."
  [paths]
  (cond
    (sequential? paths) (vec paths)
    (string? paths)     (vec (str/split paths #"[,;]\s*"))
    :else               []))

;; =============================================================================
;; Command Handlers
;; =============================================================================

(defn- handle-context-for-task
  "Gather zero-LLM-token context for kanban task(s).
   Supports single (task_id) or batch (task_ids) mode.
   Returns ctx_refs + kg_node_ids per task."
  [{:keys [task_id task_ids scope file_hints] :as params}]
  (let [ctx-ns 'hive-knowledge.kanban.context-for-task]
    (if (seq task_ids)
      ;; Batch mode
      (if-let [batch-fn (:ok (resolve-api! (symbol (str ctx-ns) "batch-context-for-tasks")))]
        (let [;; Fetch task details from kanban
              kanban-fn (:ok (resolve-api! 'hive-mcp.tools.consolidated.kanban/handle-kanban))
              tasks     (if kanban-fn
                          (->> task_ids
                               (mapv (fn [tid]
                                       (r/rescue {:id tid :title tid}
                                                 (let [result (kanban-fn {:command "list" :status "todo"})
                                                       text   (when (map? result) (:text result))
                                                       parsed (when (string? text)
                                                                (r/guard Exception nil
                                                                         ((requiring-resolve 'clojure.data.json/read-str) text :key-fn keyword)))
                                                       all    (cond (sequential? parsed) parsed
                                                                    (:tasks parsed)      (:tasks parsed)
                                                                    :else                [])]
                                                   (or (first (filter #(= tid (:id %)) all))
                                                       {:id tid :title tid}))))))
                          (mapv (fn [tid] {:id tid :title tid}) task_ids))
              result (batch-fn {:tasks tasks :scope scope :file-hints (or file_hints [])})]
          (text-result (to-json result)))
        (error-result "context-for-task namespace not available"))
      ;; Single mode
      (if task_id
        (if-let [ctx-fn (:ok (resolve-api! (symbol (str ctx-ns) "context-for-task")))]
          (let [;; Resolve task title + description from kanban when not provided
                task-detail (when-not (and (:task_title params) (:task_description params))
                              (r/rescue nil
                                (when-let [kanban-fn (:ok (resolve-api! 'hive-mcp.tools.consolidated.kanban/handle-kanban))]
                                  (let [result (kanban-fn {:command "list"})
                                        text   (when (map? result) (:text result))
                                        parsed (when (string? text)
                                                 (r/guard Exception nil
                                                          ((requiring-resolve 'clojure.data.json/read-str) text :key-fn keyword)))
                                        all    (cond (sequential? parsed) parsed
                                                     (:tasks parsed)      (:tasks parsed)
                                                     :else                [])]
                                    (first (filter #(= task_id (:id %)) all))))))
                task-title (or (:task_title params)
                               (:title task-detail)
                               task_id)
                task-desc  (or (:task_description params)
                               (:description task-detail))
                result (ctx-fn {:task-id          task_id
                                :task-title       task-title
                                :task-description task-desc
                                :scope            scope
                                :file-hints       (or file_hints [])})]
            (text-result (to-json result)))
          (error-result "context-for-task namespace not available"))
        (error-result "Provide 'task_id' (single) or 'task_ids' (batch)")))))

(defn- handle-enrich
  "Run the enrichment pipeline and return structured results.
   Required: query. Optional: scope, paths, depth, budget."
  [{:keys [query scope paths depth budget] :as _params}]
  (if-not (seq query)
    (error-result "Provide 'query' — the enrichment intent (e.g., 'IAddon system')")
    (let [wrapped (r/try-effect* :enrich/pipeline-failed
                                 (let [seed (data/make-seed
                                             {:query  query
                                              :scope  scope
                                              :paths  (parse-paths paths)
                                              :depth  (keyword (or depth "medium"))
                                              :budget budget})
                                       result (envelope/enrich! seed)]
                                   (if (:error result)
                                     result
                                     {:summary     (:summary result)
                                      :kg-node-ids (:kg-node-ids result)
                                      :ctx-refs    (:ctx-refs result)
                                      :stats       {:l1 {:files     (get-in result [:l1 :file-count] 0)
                                                         :forms     (count (get-in result [:l1 :forms] []))
                                                         :ns-graph  (count (get-in result [:l1 :ns-graph] {}))
                                                         :call-sites (count (get-in result [:l1 :call-sites] []))}
                                                    :l2 {:activated (count (get-in result [:l2 :subgraph] {}))
                                                         :clusters  (count (get-in result [:l2 :clusters] []))
                                                         :similar   (count (get-in result [:l2 :similar] []))}
                                                    :l3 {:axioms      (count (get-in result [:l3 :axioms] []))
                                                         :decisions   (count (get-in result [:l3 :decisions] []))
                                                         :conventions (count (get-in result [:l3 :conventions] []))
                                                         :exemplars   (count (get-in result [:l3 :exemplars] []))}}})))]
      (cond
        (r/err? wrapped)
        (do (log/error "enrich command failed:" (:message wrapped))
            (error-result (str "enrich failed: " (:message wrapped))))

        (:error (:ok wrapped))
        (error-result (:error (:ok wrapped)))

        :else
        (text-result (to-json (:ok wrapped)))))))

;; =============================================================================
;; Command Dispatch
;; =============================================================================

(def ^:private handlers
  {"enrich"           handle-enrich
   "context-for-task" handle-context-for-task})

(def ^:private help-text
  {:commands     (vec (sort (keys handlers)))
   :description  "Static context enrichment: deterministic L1→L2→L3 pipeline for SAA Silence phase. Also: zero-LLM-token context gathering for kanban tasks."
   :usage        {"enrich"           "Run enrichment pipeline. Required: query. Optional: scope, paths, depth, budget"
                  "context-for-task" "Gather context for kanban task(s). Provide task_id (single) or task_ids (batch). Optional: scope, file_hints"}})

(defn handle-enrichment
  "Dispatch handler for enrichment supertool commands."
  [raw-params]
  (let [{:keys [command] :as params} (normalize-params raw-params)]
    (if (= (str command) "help")
      {:content [(text-result (to-json help-text))]}
      (if-let [handler (get handlers (str command))]
        (let [wrapped (r/try-effect* :enrich/command-failed (handler params))]
          (if (r/ok? wrapped)
            (let [result (:ok wrapped)]
              (if (map? result)
                {:content [result]}
                {:content [(text-result result)]}))
            (do (log/error "enrichment:" command "failed:" (:message wrapped))
                {:content [(error-result (str command " failed: " (:message wrapped)))]
                 :isError true})))
        {:content [(error-result (str "Unknown command: " command
                                      ". Available: " (str/join ", " (sort (keys handlers)))))]
         :isError true}))))

;; =============================================================================
;; Tool Definition (IAddon contract)
;; =============================================================================

(def tool-def
  {:name        "enrich"
   :description (str "Static context enrichment: deterministic L1→L2→L3 pipeline "
                     "for SAA Silence phase. Zero-LLM-token context collection. "
                     "Also: context-for-task (zero-LLM kanban task context). "
                     "Use command='help' to list all.")
   :inputSchema {:type       "object"
                 :properties {"command"          {:type        "string"
                                                  :enum        ["enrich" "context-for-task" "help"]
                                                  :description "Enrichment operation to perform"}
                              "query"            {:type        "string"
                                                  :description "Enrichment intent — natural language query describing what context to gather"}
                              "scope"            {:type        "string"
                                                  :description "Project scope filter (project-id)"}
                              "paths"            {:oneOf [{:type "string"} {:type "array" :items {:type "string"}}]
                                                  :description "File/directory paths to analyze (comma-separated string or array)"}
                              "depth"            {:type "string"
                                                  :enum ["shallow" "medium" "deep"]
                                                  :description "Analysis depth: shallow (5 files), medium (20), deep (100)"}
                              "budget"           {:type "integer"
                                                  :description "Character budget for output (default: 5000)"}
                              "task_id"          {:type "string"
                                                  :description "Single kanban task ID for context-for-task"}
                              "task_ids"         {:type "array" :items {:type "string"}
                                                  :description "Batch kanban task IDs for context-for-task"}
                              "file_hints"       {:type "array" :items {:type "string"}
                                                  :description "Additional file paths to include in context gathering"}
                              "task_title"       {:type "string"
                                                  :description "Task title override (for context-for-task single mode)"}
                              "task_description" {:type "string"
                                                  :description "Task description override (for context-for-task single mode)"}}
                 :required   ["command"]}
   :handler     handle-enrichment})

(def tool-defs
  "All enrichment tool definitions for IAddon registration."
  [tool-def])

;; =============================================================================
;; Contracts (malli)
;; =============================================================================

(def RawParams
  "MCP tool args: string or keyword keys (normalize-params keywordizes them)."
  [:maybe [:map-of [:or :string :keyword] :any]])

(def ToolResponse
  "An MCP tool response: one text content item, :isError on failure."
  [:map
   [:content [:vector {:min 1} [:map [:type [:= "text"]] [:text :string]]]]
   [:isError {:optional true} [:= true]]])

(m/=> handle-enrichment [:=> [:cat RawParams] ToolResponse])
