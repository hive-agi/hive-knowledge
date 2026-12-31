;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.tools.kg-layer
  "L1 + L3 primitives for lsp-inference tool handlers.

   L1 (pure calculations over var-defs / call-graph):
     file-uri->path, parse-qualified-name, find-var-def,
     find-var-defs-in-ns, find-callers, find-callees,
     ns->file-path, var-def->summary, fan-key

   L3 (KG / memory enrichment — IO boundary):
     try-resolve, to-json, text-result, error-result,
     resolve-project-dir, search-related-memory, enrich-with-kg-context

   Semipublic: sibling submodules in lsp_inference.tools.* require
   these; no external namespace should depend on them directly."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-addon.host :as host]
            [malli.core :as m]))

;; =============================================================================
;; IO Bridges (requiring-resolve + JSON + MCP envelope)
;; =============================================================================

(defn try-resolve "Resolve a symbol lazily. Returns var or nil.
   Alias of hive-addon.host/resolve-var, which is the fleet's single copy." [& args] (apply host/resolve-var args))

(defn to-json
  "Serialize data to JSON string. Falls back to pr-str."
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn text-result
  "Wrap data as MCP text content item."
  [data]
  {:type "text" :text (to-json data)})

(defn error-result
  "Wrap error message as MCP text content item."
  [msg]
  {:type "text" :text (to-json {:error msg})})

;; =============================================================================
;; Project Resolution (portable — uses HCR project tree)
;; =============================================================================

(defn resolve-project-dir
  "Resolve project-id to its absolute directory via HCR project tree.
   Falls back to HIVE_ROOT/project-id convention if tree unavailable."
  [project-id]
  (or (when-let [query-fn (try-resolve 'hive-mcp.project.tree/query-project-by-id)]
        (:project/path (query-fn project-id)))
      (let [hive-root (or (System/getenv "HIVE_ROOT")
                          (str (System/getProperty "user.home") "/PP/hive"))]
        (some #(when (.exists (java.io.File. ^String %)) %)
              [(str hive-root "/" project-id)
               (str hive-root "/" project-id "-gitea")]))))

;; =============================================================================
;; L3: KG / Memory Context Bridge (Probabilistic, Best-Effort)
;; =============================================================================

(defn search-related-memory
  "L3: Semantic search for memory entries related to a query.
   Returns vector of result maps or nil on failure."
  [query scope]
  (try
    (when-let [handle (try-resolve 'hive-mcp.tools.consolidated.memory/handle-memory)]
      (let [raw (handle {:command "search"
                         :query (str query)
                         :directory (when scope (resolve-project-dir scope))
                         :limit 5})]
        (when-let [text (:text raw)]
          (when-let [parse (try-resolve 'clojure.data.json/read-str)]
            (:results (parse text :key-fn keyword))))))
    (catch Exception e
      (log/debug "L3 memory search failed:" (ex-message e))
      nil)))

(defn enrich-with-kg-context
  "L3: Attach KG context to a result map if available.
   Pure merge — no IO (search-related-memory is called by caller)."
  [result-map memory-results]
  (if (seq memory-results)
    (assoc result-map
           :kg-context (mapv #(select-keys % [:id :type :tags :preview])
                             memory-results))
    result-map))

;; =============================================================================
;; L1: Pure Resolution Calculations (Domain Layer)
;; =============================================================================

(defn file-uri->path
  "Strip file:// prefix from URI. Pure."
  [uri]
  (if (and (string? uri) (str/starts-with? uri "file://"))
    (subs uri 7)
    (str uri)))

(defn parse-qualified-name
  "Split 'ns/name' or just 'name' into [ns-filter sym-name].
   Pure calculation."
  [query]
  (let [parts (str/split (str query) #"/")]
    (if (> (count parts) 1)
      [(first parts) (second parts)]
      [nil (first parts)])))

(defn find-var-def
  "Find a var definition by name, optionally filtered by namespace.
   Pure calculation over var-defs data."
  [var-defs symbol-name ns-filter]
  (let [sym-str (str symbol-name)]
    (->> var-defs
         (filter (fn [vd]
                   (and (= (str (:name vd)) sym-str)
                        (or (nil? ns-filter)
                            (str/includes? (str (:ns vd)) (str ns-filter))))))
         first)))

(defn find-var-defs-in-ns
  "Find all var definitions matching a namespace prefix.
   Pure calculation."
  [var-defs ns-prefix]
  (let [prefix (str ns-prefix)]
    (->> var-defs
         (filter #(str/starts-with? (str (:ns %)) prefix))
         vec)))

(defn find-callers
  "Find direct callers of a function from call-graph.
   Pure calculation."
  [call-graph target-ns target-fn]
  (let [ns-str (str target-ns)
        fn-str (str target-fn)]
    (->> call-graph
         (filter (fn [edge]
                   (and (= (str (:callee-ns edge)) ns-str)
                        (= (str (:callee-fn edge)) fn-str))))
         (mapv (fn [edge]
                 {:ns   (str (:caller-ns edge))
                  :fn   (str (:caller-fn edge))
                  :file (file-uri->path (str (:file edge)))
                  :line (:row edge)})))))

(defn find-callees
  "Find direct callees of a function from call-graph.
   Pure calculation."
  [call-graph caller-ns-str caller-fn-str]
  (let [ns-str (str caller-ns-str)
        fn-str (str caller-fn-str)]
    (->> call-graph
         (filter (fn [edge]
                   (and (= (str (:caller-ns edge)) ns-str)
                        (= (str (:caller-fn edge)) fn-str))))
         (mapv (fn [edge]
                 {:ns   (str (:callee-ns edge))
                  :fn   (str (:callee-fn edge))
                  :file (file-uri->path (str (:file edge)))
                  :line (:row edge)})))))

(defn ns->file-path
  "Resolve namespace to file path from var-defs.
   Pure calculation."
  [var-defs ns-name]
  (let [ns-str (str ns-name)]
    (some->> var-defs
             (filter #(= (str (:ns %)) ns-str))
             first
             :file
             file-uri->path)))

(defn var-def->summary
  "Extract a display summary from a var-def. Pure."
  [vd]
  {:name     (str (:name vd))
   :line     (:row vd)
   :arglists (:arglists vd)
   :private? (:private? vd)})

(defn fan-key
  "Build the fan-metrics lookup key for a var-def. Pure."
  [vd]
  (str "ns:" (:ns vd) "/" (:name vd)))

;; =============================================================================
;; Contracts
;; =============================================================================

;; MCP envelope item produced by text-result / error-result.
(def ^:private McpTextItem [:map [:type [:= "text"]] [:text :string]])

(m/=> try-resolve [:=> [:cat :any] [:maybe [:fn {:error/message "should be a Var"} var?]]])
(m/=> to-json     [:=> [:cat :any] :string])
(m/=> text-result [:=> [:cat :any] McpTextItem])
(m/=> error-result [:=> [:cat :any] McpTextItem])

;; IO: resolves via HCR tree or HIVE_ROOT convention; nil when neither matches.
(m/=> resolve-project-dir [:=> [:cat :any] [:maybe :string]])

;; IO: best-effort semantic search; nil on any failure or absence of the host.
(m/=> search-related-memory [:=> [:cat :any :any] :any])

(m/=> enrich-with-kg-context [:=> [:cat :map :any] :map])

(m/=> file-uri->path [:=> [:cat :any] :string])

(m/=> parse-qualified-name
      [:=> [:cat :any]
       [:tuple [:maybe :string] [:maybe :string]]])

(m/=> find-var-def
      [:=> [:cat [:sequential :map] :any :any]
       [:maybe :map]])

(m/=> find-var-defs-in-ns
      [:=> [:cat [:sequential :map] :any]
       [:vector :map]])

(def ^:private CallerEntry
  [:map [:ns :string] [:fn :string] [:file :string] [:line :any]])

(m/=> find-callers
      [:=> [:cat [:sequential :map] :any :any]
       [:vector CallerEntry]])

(m/=> find-callees
      [:=> [:cat [:sequential :map] :any :any]
       [:vector CallerEntry]])

(m/=> ns->file-path
      [:=> [:cat [:sequential :map] :any]
       [:maybe :string]])

(m/=> var-def->summary
      [:=> [:cat :map]
       [:map [:name :string] [:line :any] [:arglists :any] [:private? :any]]])

(m/=> fan-key [:=> [:cat :map] :string])
