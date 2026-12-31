;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.navigate
  "Navigate handler decomposition — IO Sandwich pattern.

   Pipeline: resolve (IO) → compute (pure) → enrich (IO) → assemble (pure)

   Composes L1 (var-defs + call-graph), L2 (fan metrics), and
   L3 (KG/memory context) for symbol navigation."
  (:require [hive-knowledge.lsp-inference.core :as lsp-core]
            [hive-knowledge.lsp-inference.graph :as graph]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Private Helpers (Pure Calculations — local copies to avoid coupling)
;; =============================================================================

(defn- file-uri->path
  "Strip file:// prefix from URI. Pure."
  [uri]
  (if (and (string? uri) (str/starts-with? uri "file://"))
    (subs uri 7)
    (str uri)))

(defn- fan-key
  "Build the fan-metrics lookup key for a var-def. Pure."
  [vd]
  (str "ns:" (:ns vd) "/" (:name vd)))

(defn- find-var-def
  "Find a var definition by name, optionally filtered by namespace. Pure."
  [var-defs symbol-name ns-filter]
  (let [sym-str (str symbol-name)]
    (->> var-defs
         (filter (fn [vd]
                   (and (= (str (:name vd)) sym-str)
                        (or (nil? ns-filter)
                            (str/includes? (str (:ns vd)) (str ns-filter))))))
         first)))

(defn- find-callers
  "Find direct callers of a function from call-graph. Pure."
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

(defn- find-callees
  "Find direct callees of a function from call-graph. Pure."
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

;; =============================================================================
;; Private Helpers (IO Bridges)
;; =============================================================================

(defn- resolve-project-dir
  "Resolve project-id to its absolute directory. IO."
  [project-id]
  (or (when-let [query-fn (try-resolve 'hive-mcp.project.tree/query-project-by-id)]
        (:project/path (query-fn project-id)))
      (let [hive-root (or (System/getenv "HIVE_ROOT")
                          (str (System/getProperty "user.home") "/PP/hive"))]
        (some #(when (.exists (java.io.File. ^String %)) %)
              [(str hive-root "/" project-id)
               (str hive-root "/" project-id "-gitea")]))))

(defn- search-related-memory
  "L3: Semantic search for memory entries related to a query. IO."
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

(defn- resolve-structural-core
  "Resolve structural.core functions via requiring-resolve. Returns fn or nil."
  [fn-name]
  (try-resolve (symbol "hive-shape.core" fn-name)))

;; =============================================================================
;; IO Sandwich: Step 1 — Resolve (IO)
;; =============================================================================

(defn resolve-navigate-data
  "IO: LSP data resolution + var-def lookup.
   Returns {:lsp-data ... :vd ...} or {:error ...}."
  [{:keys [symbol ns scope]}]
  (let [lsp-data (lsp-core/resolve-lsp-data {:project-id (or scope "hive-mcp")})]
    (if (:error lsp-data)
      {:error (:error lsp-data)}
      {:lsp-data lsp-data
       :vd      (find-var-def (:var-defs lsp-data) symbol ns)})))

;; =============================================================================
;; IO Sandwich: Step 2 — Compute (Pure)
;; =============================================================================

(defn compute-navigate-graph
  "PURE: callers, callees, and fan metrics from resolved data.
   Returns {:callers [...] :callees [...] :fan-metrics {...}}."
  [{:keys [call-graph vd]}]
  (if-not vd
    {:callers [] :callees [] :fan-metrics nil}
    (let [callers (find-callers call-graph (:ns vd) (:name vd))
          callees (find-callees call-graph (:ns vd) (:name vd))
          fk      (fan-key vd)
          fan     (get (graph/compute-fan-metrics call-graph) fk)]
      {:callers     callers
       :callees     callees
       :fan-metrics fan})))

;; =============================================================================
;; IO Sandwich: Step 3 — Enrich (IO)
;; =============================================================================

(defn- extract-structural-context
  "IO: Resolve structural outline for a var-def.
   Best-effort, returns nil on failure."
  [vd]
  (rescue nil
    (when-let [outline-fn (resolve-structural-core "outline")]
          (let [file-path (file-uri->path (str (:file vd)))
                result    (outline-fn {:file file-path})]
            (when-not (:error result)
              (when-let [form (some #(when (= (:name %) (str (:name vd))) %)
                                    (:forms result))]
                {:form-body  (:body-str form)
                 :arities    (:arities form)
                 :docstring  (:docstring form)
                 :complexity {:nesting-depth (:nesting-depth form)
                              :let-bindings  (:let-bindings form)
                              :cond-branches (:cond-branches form)}}))))))

(defn enrich-navigate-context
  "IO: KG memory search + structural outline.
   Returns {:memory-hits [...] :structural {...}}."
  [{:keys [vd scope]}]
  (if-not vd
    {:memory-hits nil :structural nil}
    {:memory-hits (search-related-memory
                   (str (:ns vd) "/" (:name vd))
                   (or scope "hive-mcp"))
     :structural  (extract-structural-context vd)}))

;; =============================================================================
;; IO Sandwich: Step 4 — Assemble (Pure)
;; =============================================================================

(defn- build-definition
  "PURE: Build definition map from var-def."
  [vd]
  (when vd
    {:file      (file-uri->path (str (:file vd)))
     :line      (:row vd)
     :namespace (str (:ns vd))
     :arglists  (:arglists vd)
     :private?  (:private? vd)
     :macro?    (:macro? vd)}))

(defn- enrich-with-kg
  "PURE: Attach KG context to result if memory results available."
  [result-map memory-results]
  (if (seq memory-results)
    (assoc result-map
           :kg-context (mapv #(select-keys % [:id :type :tags :preview])
                             memory-results))
    result-map))

(defn assemble-navigate-result
  "PURE: Merge definition + graph + context into response map.
   Returns the complete navigate response (without text-result wrapping)."
  [{:keys [symbol vd graph-data context-data]}]
  (-> {:symbol      (str symbol)
       :definition  (build-definition vd)
       :callers     (:callers graph-data [])
       :callees     (:callees graph-data [])
       :fan-metrics (:fan-metrics graph-data)
       :structural  (:structural context-data)}
      (enrich-with-kg (:memory-hits context-data))))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private NavigateParams
  [:map
   [:symbol {:optional true} :any]
   [:ns     {:optional true} :any]
   [:scope  {:optional true} [:maybe :string]]])

(m/=> resolve-navigate-data
      [:=> [:cat NavigateParams]
       [:map
        [:error {:optional true} :any]
        [:lsp-data {:optional true} :any]
        [:vd {:optional true} :any]]])

(m/=> compute-navigate-graph
      [:=> [:cat [:map
                  [:call-graph :any]
                  [:vd :any]]]
       [:map
        [:callers     [:vector :any]]
        [:callees     [:vector :any]]
        [:fan-metrics :any]]])

(m/=> enrich-navigate-context
      [:=> [:cat [:map
                  [:vd :any]
                  [:scope {:optional true} [:maybe :string]]]]
       [:map
        [:memory-hits :any]
        [:structural  :any]]])

(m/=> assemble-navigate-result
      [:=> [:cat [:map
                  [:symbol :any]
                  [:vd :any]
                  [:graph-data :map]
                  [:context-data :map]]]
       [:map
        [:symbol   :string]
        [:callers  [:vector :any]]
        [:callees  [:vector :any]]]])
