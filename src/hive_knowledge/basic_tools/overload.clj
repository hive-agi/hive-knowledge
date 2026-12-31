;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.overload
  "Overshadow handlers for basic file tools.

   Registers tools with SAME names as basic-tools-mcp (read_file, file_write,
   grep, glob_files). IAddon last-write-wins + excluded-tools suppresses the
   originals — transparent capability escalation.

   The read_file / file_write handlers additionally bridge the MCP tool
   surface to the carto-editing :file/read and :file/write event pipelines
   via hive.events/dispatch-sync. Enrichment and impact summaries
   are computed synchronously (inside the :before/:after interceptor chain)
   and appended to the response as a '=== Carto ===' / '=== Carto Impact ==='
   text block alongside the raw content.

   Each handler falls back gracefully:
   - dispatch-sync unavailable  -> plain basic-tools-mcp behavior
   - dispatch throws / times out -> plain basic-tools-mcp behavior
   - :carto/budget-exhausted     -> plain basic-tools-mcp behavior"
  (:require [hive-knowledge.basic-tools.smart :as smart]
            [hive-knowledge.basic-tools.response :as response]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive.events :as ev]
            [malli.core :as m]))

;; =============================================================================
;; Resolution Helpers (lazy, no compile-time deps)
;; =============================================================================

(defn- try-resolve [sym]
  (rescue nil
    (requiring-resolve sym)))

(defn- basic-read-file
  "Fallback: delegate to basic-tools-mcp file_core/read-file."
  [params]
  (when-let [read-fn (try-resolve 'basic-tools-mcp.file-core/read-file)]
    (let [result (read-fn params)]
      (when-let [ok? (try-resolve 'hive-dsl.result/ok?)]
        (when (ok? result)
          (:ok result))))))

(defn- basic-write-file
  "Fallback: delegate to basic-tools-mcp file_core/write-file.
   Returns the ok text on success, or nil on failure."
  [params]
  (when-let [write-fn (try-resolve 'basic-tools-mcp.file-core/write-file)]
    (let [result (write-fn params)]
      (when-let [ok? (try-resolve 'hive-dsl.result/ok?)]
        (when (ok? result)
          (:ok result))))))

(defn- basic-grep-files
  "Fallback: delegate to basic-tools-mcp file_core/grep-files."
  [params]
  (when-let [grep-fn (try-resolve 'basic-tools-mcp.file-core/grep-files)]
    (let [result (grep-fn params)]
      (when-let [ok? (try-resolve 'hive-dsl.result/ok?)]
        (when (ok? result)
          (:ok result))))))

(defn- basic-glob-files
  "Fallback: delegate to basic-tools-mcp file_core/glob-files."
  [params]
  (when-let [glob-fn (try-resolve 'basic-tools-mcp.file-core/glob-files)]
    (let [result (glob-fn params)]
      (when-let [ok? (try-resolve 'hive-dsl.result/ok?)]
        (when (ok? result)
          (:ok result))))))

(defn- basic-edit-file
  "Fallback: delegate to basic-tools-mcp file.edit/edit-file.
   Returns the ok text on success, or nil on failure."
  [params]
  (when-let [edit-fn (try-resolve 'basic-tools-mcp.file.edit/edit-file)]
    (let [result (edit-fn params)]
      (when-let [ok? (try-resolve 'hive-dsl.result/ok?)]
        (when (ok? result)
          (:ok result))))))

;; =============================================================================
;; MCP Response Helpers
;; =============================================================================

(defn- text-content [text]
  {:content [{:type "text" :text (str text)}]})

(defn- error-content [msg]
  {:content [{:type "text" :text (str msg)}] :isError true})

;; =============================================================================
;; Param normalization (MCP sends string keys)
;; =============================================================================

(defn- normalize-params [m]
  (into {} (map (fn [[k v]] [(if (string? k) (keyword k) k) v])) m))

;; =============================================================================
;; Carto dispatch bridge (:file/read and :file/write)
;; =============================================================================

(defn- dispatch-carto
  "Run a carto-editing event (e.g. [:file/read params]) through
   hive.events/dispatch-sync and return the resulting context map, or nil on
   any failure.

   Pure boundary, never throws. Synchronous deliberately: the caller reads the
   returned context, so hive.events/dispatch (which is async) would return
   before the effects it needs exist."
  [event]
  (try
    (ev/dispatch-sync event)
    (catch Exception e
      (log/debug "carto dispatch failed for" (first event) ":" (ex-message e))
      nil)))

(defn- budget-exhausted?
  "True if a carto-enrichment effect is a budget-exhausted placeholder."
  [enrichment]
  (boolean (or (:carto/budget-exhausted enrichment)
               (= :carto/budget-exhausted (:error enrichment)))))

(defn- extract-read-enrichment
  "Pull [:effects :carto-enrichment] out of a dispatch-sync result, if any."
  [ctx]
  (when-let [e (get-in ctx [:effects :carto-enrichment])]
    (when-not (budget-exhausted? e)
      e)))

(defn- extract-write-summary
  "Pull [:effects :carto-write-summary] out of a dispatch-sync result, if any."
  [ctx]
  (get-in ctx [:effects :carto-write-summary]))

(defn- enqueue-piggyback!
  "Fire-and-forget enqueue of a write-summary onto the originating caller's
   async-result buffer so it surfaces as a ---TOOLRESULT--- block on the
   caller's next tool call.

   No-op when:
   - caller-id is nil/blank (coordinator / local eval has no :_caller_id)
   - write-summary is nil (carto path returned no impact)
   - hive-mcp.channel.async-result/enqueue-result! is unavailable

   Single recipient: only the agent that issued the edit receives this.
   Never broadcast."
  [caller-id tool-name write-summary]
  (when (and caller-id
             (not (str/blank? (str caller-id)))
             write-summary)
    (when-let [enqueue! (try-resolve 'hive-mcp.channel.async-result/enqueue-result!)]
      (future
        (try
          (enqueue! caller-id
                    {:task-id (str (java.util.UUID/randomUUID))
                     :tool    tool-name
                     :status  :ok
                     :result  {:carto/file-changed write-summary}})
          (catch Exception e
            (log/debug "enqueue-piggyback! failed for" tool-name
                       "caller" caller-id ":" (ex-message e))))))))

;; =============================================================================
;; Overshadow Handlers
;; =============================================================================

(defn handle-read-file
  "Smart read_file: enriched with outline + provenance + KG context, plus a
   carto-editing '=== Carto ===' block from the :file/read event chain.
   Falls back to basic read on failure."
  [raw-params]
  (let [params (normalize-params raw-params)
        ;; Fire the carto :file/read pipeline synchronously. This runs
        ;; carto-freshness + carto-enrich interceptors and returns the
        ;; enriched form outline in [:effects :carto-enrichment].
        ctx        (dispatch-carto [:file/read params])
        enrichment (extract-read-enrichment ctx)
        carto-read (when enrichment (response/read-outline enrichment))
        carto-tail (response/render-read-section carto-read)]
    (try
      (let [result (smart/smart-read-file params)
            body   (if (and (string? result) (not (str/blank? result)))
                     result
                     (basic-read-file params))]
        (if body
          (text-content (str body (or carto-tail "")))
          (error-content (str "File not found: " (:path params)))))
      (catch Exception e
        (log/debug "Smart read_file failed, falling back to basic:" (ex-message e))
        (if-let [basic (basic-read-file params)]
          (text-content (str basic (or carto-tail "")))
          (error-content (str "read_file failed: " (ex-message e))))))))

(defn handle-file-write
  "Overshadow file_write: writes via the carto-editing :file/write event chain
   (carto-resolve :before + carto-propagate :after), extracts a synchronous
   :carto-write-summary from effects, and appends a '=== Carto Impact ==='
   block to the response.

   When the originating caller has a :_caller_id (headless ling spawned with
   CLAUDE_SWARM_SLAVE_ID), the write-summary is ALSO enqueued onto that
   caller's per-agent async-result buffer so it surfaces as a
   ---TOOLRESULT--- block on their next tool call. Single recipient, never
   broadcast.

   If dispatch is unavailable or errors, falls back to the plain basic
   file_write implementation so the write itself is never blocked by the
   carto pipeline."
  [raw-params]
  (let [params    (normalize-params raw-params)
        caller-id (:_caller_id params)
        ctx       (dispatch-carto [:file/write params])
        summary   (some-> ctx extract-write-summary)
        impact    (response/write-impact summary)
        tail      (response/render-write-section impact)]
    (enqueue-piggyback! caller-id "file_write" summary)
    (cond
      ;; Dispatch ran the write itself via its event handler — confirm by
      ;; checking for either a summary or the absence of an :error effect.
      (and ctx (not (get-in ctx [:effects :error])))
      (text-content (str "File written: " (:file_path params) (or tail "")))

      :else
      ;; Dispatch unavailable / failed — write through basic-tools-mcp.
      (if-let [basic (basic-write-file params)]
        (text-content (str basic (or tail "")))
        (error-content (str "file_write failed for " (:file_path params)))))))

(defn handle-edit
  "Overshadow edit: surgical text edit via basic-tools-mcp file.edit/edit-file,
   then dispatches the existing :file/write event chain so carto-propagate
   reindexes the file (snippet-stale + edges-dirty) and a '=== Carto Impact ==='
   block can be appended.

   When the originating caller has a :_caller_id (headless ling spawned with
   CLAUDE_SWARM_SLAVE_ID), the write-summary is ALSO enqueued onto that
   caller's per-agent async-result buffer so it surfaces as a
   ---TOOLRESULT--- block on their next tool call. Single recipient, never
   broadcast.

   basic-tools-mcp.file.edit/edit-file already validates balanced delimiters
   for Clojure source files (.clj/.cljc/.cljs/.edn) before spitting, so the
   edit is rejected at the boundary if the patch would produce unbalanced
   content.

   Falls back to plain basic edit when dispatch is unavailable."
  [raw-params]
  (let [params    (normalize-params raw-params)
        caller-id (:_caller_id params)
        ok-text   (basic-edit-file params)]
    (if-not ok-text
      (error-content (str "edit failed for " (:file_path params)))
      ;; Edit succeeded on disk. Fire the carto :file/write event so the
      ;; existing carto-propagate interceptor reindexes the file.
      (let [ctx     (dispatch-carto [:file/write {:file_path  (:file_path params)
                                                  :_post-edit? true}])
            summary (some-> ctx extract-write-summary)
            impact  (response/write-impact summary)
            tail    (response/render-write-section impact)]
        (enqueue-piggyback! caller-id "edit" summary)
        (text-content (str ok-text (or tail "")))))))

(defn handle-grep
  "Smart grep: basic ripgrep + structural outline + KG context for top files.
   Falls back to basic output if enrichment fails."
  [raw-params]
  (let [params (normalize-params raw-params)]
    (try
      (if-let [basic-output (basic-grep-files params)]
        (let [file-paths (smart/parse-grep-file-paths basic-output)
              enriched   (rescue basic-output
                           (smart/enrich-grep-results
                                                       {:basic-output basic-output
                                                        :pattern      (:pattern params)
                                                        :file-paths   file-paths}))]
          (text-content enriched))
        (error-content (str "grep failed for pattern: " (:pattern params))))
      (catch Exception e
        (log/debug "grep failed:" (ex-message e))
        (error-content (str "grep failed: " (ex-message e)))))))

(defn handle-glob-files
  "Smart glob_files: basic glob + structural metadata + KG context.
   Falls back to basic output if enrichment fails."
  [raw-params]
  (let [params (normalize-params raw-params)]
    (try
      (if-let [basic-output (basic-glob-files params)]
        (let [file-paths (->> (str/split-lines (str basic-output))
                              (remove str/blank?)
                              vec)
              enriched   (rescue basic-output
                           (smart/enrich-glob-results
                                                       {:basic-output basic-output
                                                        :file-paths   file-paths}))]
          (text-content enriched))
        (error-content (str "No matches for pattern: " (:pattern params))))
      (catch Exception e
        (log/debug "glob_files failed:" (ex-message e))
        (error-content (str "glob_files failed: " (ex-message e)))))))

;; =============================================================================
;; Tool Definitions (same inputSchema as basic-tools-mcp)
;; =============================================================================

(def tool-defs
  [{:name        "read_file"
    :description "Read the contents of a file.

Parameters:
- path: Absolute path to the file
- offset: Line number to start from (optional, default: 0)
- limit: Max lines to read (optional, default: 2000)

Enriched: when carto-editing is active, the response also includes a
'=== Carto ===' section with a flat outline of forms in the file plus
hints about top callers and recently-edited lineage."
    :inputSchema {:type       "object"
                  :properties {:path   {:type "string"
                                        :description "Absolute path to the file"}
                               :offset {:type "integer"
                                        :description "Line to start from (default: 0)"}
                               :limit  {:type "integer"
                                        :description "Max lines to read (default: 2000)"}}
                  :required   ["path"]}
    :handler     handle-read-file}

   {:name        "file_write"
    :description "Write content to a file. Creates parent directories if needed.

Enriched: when carto-editing is active, the response also includes a
'=== Carto Impact ===' section summarizing changed top-level forms,
signature diffs, affected caller count, and a short list of risky callers."
    :inputSchema {:type       "object"
                  :properties {:file_path {:type "string"
                                           :description "Absolute path to write"}
                               :content   {:type "string"
                                           :description "Content to write"}}
                  :required   ["file_path" "content"]}
    :handler     handle-file-write}

   {:name        "edit"
    :description "Surgical text edit. Replaces an exact substring in a file.

For Clojure source files (.clj/.cljc/.cljs/.edn) the post-edit content is
validated for balanced delimiters at the basic-tools-mcp boundary; unbalanced
edits are rejected before disk write.

Enriched: when carto-editing is active, the post-edit pipeline reindexes
the file via the :file/write event chain and appends a
'=== Carto Impact ===' section summarizing changed forms and affected callers.

For form-level Clojure edits prefer the structural codebase-map write-form
tool — edit is the line/text-level fallback."
    :inputSchema {:type       "object"
                  :properties {:file_path   {:type        "string"
                                             :description "Absolute path to the file"}
                               :old_string  {:type        "string"
                                             :description "Exact substring to replace"}
                               :new_string  {:type        "string"
                                             :description "Replacement text (empty deletes)"}
                               :replace_all {:type        "boolean"
                                             :description "Replace every occurrence (default false)"}}
                  :required   ["file_path" "old_string" "new_string"]}
    :handler     handle-edit}

   {:name        "grep"
    :description "Search for patterns in files using ripgrep.

Examples:
- grep(pattern: \"defn.*foo\")
- grep(pattern: \"TODO\", path: \"src/\", include: \"*.clj\")"
    :inputSchema {:type       "object"
                  :properties {:pattern     {:type "string"
                                             :description "Regex pattern to search"}
                               :path        {:type "string"
                                             :description "Directory to search (default: cwd)"}
                               :include     {:type "string"
                                             :description "File pattern to include (e.g. *.clj)"}
                               :max_results {:type "integer"
                                             :description "Max results (default: 100)"}}
                  :required   ["pattern"]}
    :handler     handle-grep}

   {:name        "glob_files"
    :description "Find files matching a glob pattern.

Examples:
- glob_files(pattern: \"**/*.clj\")
- glob_files(pattern: \"src/**/*.cljs\", path: \"/project\")"
    :inputSchema {:type       "object"
                  :properties {:pattern {:type "string"
                                         :description "Glob pattern (e.g. **/*.clj)"}
                               :path    {:type "string"
                                         :description "Root directory (default: cwd)"}}
                  :required   ["pattern"]}
    :handler     handle-glob-files}])

(def ^:private RawParams
  [:map-of [:or :string :keyword] :any])

(def ^:private McpContent
  [:map [:content [:vector [:map [:type [:= "text"]] [:text :string]]]]
   [:isError {:optional true} [:= true]]])

(m/=> handle-read-file [:=> [:cat RawParams] McpContent])

(m/=> handle-file-write [:=> [:cat RawParams] McpContent])

(m/=> handle-edit [:=> [:cat RawParams] McpContent])

(m/=> handle-grep [:=> [:cat RawParams] McpContent])

(m/=> handle-glob-files [:=> [:cat RawParams] McpContent])