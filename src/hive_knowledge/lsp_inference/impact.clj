;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.impact
  "Impact analysis decomposition (IO Sandwich pattern).

   Decomposes the monolithic handle-impact into four SRP-compliant fns:
   1. resolve-impact-data    — IO: LSP resolution + target lookup
   2. compute-impact-metrics — PURE: fan metrics, protocol impls, transitive callers
   3. enrich-impact-context  — IO: KG memory search + structural form body
   4. assemble-impact-result — PURE: merge all layers into final response map

   Orchestrated by handle-impact in tools.clj:
   resolve (IO) → compute (pure) → enrich (IO) → assemble (pure)"
  (:require [hive-knowledge.lsp-inference.core :as lsp-core]
            [hive-knowledge.lsp-inference.graph :as graph]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Pure Helpers (leaf fns — stable, shared by convention with tools.clj)
;; =============================================================================

(defn- file-uri->path
  "Strip file:// prefix from URI. Pure."
  [uri]
  (if (and (string? uri) (str/starts-with? uri "file://"))
    (subs uri 7)
    (str uri)))

(defn- parse-qualified-name
  "Split 'ns/name' or just 'name' into [ns-filter sym-name]. Pure."
  [query]
  (let [parts (str/split (str query) #"/")]
    (if (> (count parts) 1)
      [(first parts) (second parts)]
      [nil (first parts)])))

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

(defn- transitive-callers
  "Find transitive callers up to depth N via BFS. Pure."
  [call-graph target-ns target-fn max-depth]
  (loop [frontier [{:ns (str target-ns) :fn (str target-fn)}]
         visited  #{}
         depth    0
         result   []]
    (if (or (>= depth max-depth) (empty? frontier))
      result
      (let [new-callers (mapcat (fn [{:keys [ns fn]}]
                                  (find-callers call-graph ns fn))
                                frontier)
            novel       (remove #(visited (str (:ns %) "/" (:fn %))) new-callers)
            novel-keys  (set (map #(str (:ns %) "/" (:fn %)) novel))]
        (recur (vec novel)
               (into visited novel-keys)
               (inc depth)
               (into result (map #(assoc % :depth (inc depth)) novel)))))))

(defn- fan-key
  "Build the fan-metrics lookup key for a var-def. Pure."
  [vd]
  (str "ns:" (:ns vd) "/" (:name vd)))

(defn- classify-symbol
  "Classify a single symbol key in fan-metrics classified data. Pure."
  [classified fk]
  (cond
    (some #(= fk (:key %)) (:hotspots classified)) "hotspot"
    (some #(= fk (:key %)) (:hubs classified))     "hub"
    (some #(= fk (:key %)) (:complex classified))  "complex"
    :else                                           "normal"))

;; =============================================================================
;; IO Sandwich: Step 1 — Resolve (IO)
;; =============================================================================

(defn resolve-impact-data
  "IO: Gather LSP data, find target var, get direct callers/callees.
   Returns {:lsp-data :vd :direct-callers :direct-callees :target-ns :target-fn :max-depth}
   or {:error ...}."
  [{:keys [target scope depth]}]
  (let [max-depth      (or depth 2)
        project-params {:project-id (or scope "hive-mcp")}
        lsp-data       (lsp-core/resolve-lsp-data project-params)]
    (if (:error lsp-data)
      {:error (:error lsp-data)}
      (let [[target-ns target-fn] (parse-qualified-name target)
            vd (find-var-def (:var-defs lsp-data) target-fn target-ns)]
        {:lsp-data       lsp-data
         :vd             vd
         :target-ns      target-ns
         :target-fn      target-fn
         :max-depth      max-depth
         :direct-callers (when vd
                           (find-callers (:call-graph lsp-data)
                                         (:ns vd) (:name vd)))
         :direct-callees (when vd
                           (find-callees (:call-graph lsp-data)
                                         (:ns vd) (:name vd)))}))))

;; =============================================================================
;; IO Sandwich: Step 2 — Compute (PURE)
;; =============================================================================

(defn compute-impact-metrics
  "PURE: Fan classification, protocol impls, transitive callers from call-graph.
   Takes resolved data, returns {:fan-data :label :proto-impls :transitive}."
  [{:keys [lsp-data vd target-fn max-depth]}]
  (let [fm         (graph/compute-fan-metrics (:call-graph lsp-data))
        fk         (when vd (fan-key vd))
        fan-data   (when fk (get fm fk))
        classified (graph/classify-fan-metrics fm)
        label      (when fk (classify-symbol classified fk))]
    {:fan-data    fan-data
     :label       (or label "unknown")
     :proto-impls (->> (:impls (graph/protocol-implementation-graph
                                (:var-defs lsp-data)))
                       (filter #(or (= (str (:impl-name %)) (str target-fn))
                                    (= (str (:protocol-name %)) (str target-fn))))
                       vec)
     :transitive  (when vd
                    (transitive-callers (:call-graph lsp-data)
                                        (:ns vd) (:name vd) max-depth))}))

;; =============================================================================
;; IO Sandwich: Step 3 — Enrich (IO)
;; =============================================================================

(defn- resolve-project-dir
  "Resolve project-id to directory via HCR project tree. IO."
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
                         :query   (str query)
                         :directory (when scope (resolve-project-dir scope))
                         :limit   5})]
        (when-let [text (:text raw)]
          (when-let [parse (try-resolve 'clojure.data.json/read-str)]
            (:results (parse text :key-fn keyword))))))
    (catch Exception e
      (log/debug "L3 memory search failed:" (ex-message e))
      nil)))

(defn enrich-impact-context
  "IO: KG memory search + structural form body.
   Takes {:keys [vd scope]}, returns {:memory-hits :form-context}."
  [{:keys [vd scope]}]
  (let [memory-hits  (when vd
                       (search-related-memory
                        (str (:ns vd) "/" (:name vd))
                        (or scope "hive-mcp")))
        form-context (when vd
                       (rescue nil
                         (when-let [extract-fn (try-resolve
                                                                         (symbol "hive-shape.core"
                                                                                 "extract-form"))]
                                                    (let [result (extract-fn {:file (file-uri->path (str (:file vd)))
                                                                              :name (str (:name vd))})]
                                                      (when-not (:error result) result)))))]
    {:memory-hits  memory-hits
     :form-context form-context}))

;; =============================================================================
;; IO Sandwich: Step 4 — Assemble (PURE)
;; =============================================================================

(defn assemble-impact-result
  "PURE: Merge resolved data, metrics, and context into final response map."
  [{:keys [target vd direct-callers metrics context]}]
  (let [{:keys [fan-data label proto-impls transitive]} metrics
        {:keys [memory-hits form-context]} context
        base {:target             (str target)
              :resolved?          (some? vd)
              :definition         (when vd
                                    {:file      (file-uri->path (str (:file vd)))
                                     :line      (:row vd)
                                     :namespace (str (:ns vd))})
              :direct-callers     (or direct-callers [])
              :transitive-callers (or transitive [])
              :fan-in             (get fan-data :fan-in 0)
              :fan-out            (get fan-data :fan-out 0)
              :classification     label
              :protocol-impls     proto-impls
              :form-context       form-context}]
    (if (seq memory-hits)
      (assoc base :kg-context (mapv #(select-keys % [:id :type :tags :preview])
                                    memory-hits))
      base)))

;; =============================================================================
;; Contracts
;; =============================================================================

(def ^:private ImpactParams
  [:map
   [:target {:optional true} :any]
   [:scope  {:optional true} [:maybe :string]]
   [:depth  {:optional true} [:maybe nat-int?]]])

(def ^:private ResolvedImpact
  "Step-1 output. On the error track only {:error kw} is present."
  [:map
   [:error {:optional true} :any]
   [:lsp-data {:optional true} :any]
   [:vd {:optional true} :any]
   [:target-ns {:optional true} [:maybe :string]]
   [:target-fn {:optional true} [:maybe :string]]
   [:max-depth {:optional true} nat-int?]
   [:direct-callers {:optional true} :any]
   [:direct-callees {:optional true} :any]])

(def ^:private ImpactMetrics
  "Step-2 output."
  [:map
   [:fan-data    :any]
   [:label       :string]
   [:proto-impls :any]
   [:transitive  :any]])

(m/=> resolve-impact-data [:=> [:cat ImpactParams] ResolvedImpact])

(m/=> compute-impact-metrics
      [:=> [:cat [:map
                  [:lsp-data  :map]
                  [:vd        :any]
                  [:target-fn :any]
                  [:max-depth nat-int?]]]
       ImpactMetrics])

(m/=> enrich-impact-context
      [:=> [:cat [:map
                  [:vd    :any]
                  [:scope {:optional true} [:maybe :string]]]]
       [:map
        [:memory-hits  :any]
        [:form-context :any]]])

(m/=> assemble-impact-result
      [:=> [:cat [:map
                  [:target :any]
                  [:vd :any]
                  [:direct-callers :any]
                  [:metrics :map]
                  [:context :map]]]
       [:map
        [:target :string]
        [:resolved? :boolean]]])
