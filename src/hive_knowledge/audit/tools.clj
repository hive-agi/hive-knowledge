;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.audit.tools
  "IO boundary for the audit pipeline.

   Collects data from all sources (LSP, kondo, structural, KG),
   feeds pure detectors, runs pure pipeline, formats MCP response.

   IO Sandwich:
   ACTION:      Resolve LSP data, run kondo lint, read files for structural analysis
   CALCULATION: Run detectors (pure), run pipeline (pure)
   ACTION:      Search memory for KG enrichment, format MCP response"
  (:require [hive-knowledge.audit.detectors :as det]
            [hive-knowledge.audit.pipeline :as pipeline]
            [hive-knowledge.lsp-inference.core :as lsp-core]
            [hive-knowledge.lsp-inference.graph :as graph]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Lazy Resolution Helpers
;; =============================================================================

(defn- to-json
  "Serialize data to JSON string. Falls back to pr-str."
  [data]
  (if-let [write-str (try-resolve 'clojure.data.json/write-str)]
    (write-str data)
    (pr-str data)))

(defn- text-result
  "Wrap data as MCP text content item."
  [data]
  {:type "text" :text (to-json data)})

;; =============================================================================
;; Project Resolution (portable — uses HCR project tree)
;; =============================================================================

(defn- resolve-project-dir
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
;; IO: Data Collection
;; =============================================================================

(defn- run?
  "Check if a detector should run given the active set."
  [active-set detector-key]
  (or (contains? active-set :all) (contains? active-set detector-key)))

(defn- collect-structural-data
  "Collect form-level complexity data for unique files in var-defs.
   Returns [{:name :ns :file :line :nesting-depth :let-bindings :cond-branches}]"
  [var-defs ns-filter]
  (try
    (when-let [outline-fn (try-resolve 'hive-shape.core/outline)]
      (let [files (->> var-defs
                       (filter (fn [vd]
                                 (or (nil? ns-filter)
                                     (str/starts-with? (str (:ns vd)) ns-filter))))
                       (map :file)
                       (remove nil?)
                       (map (fn [f] (if (str/starts-with? f "file://") (subs f 7) f)))
                       distinct
                       (take 50))] ;; cap to avoid scanning hundreds of files
        (->> files
             (mapcat (fn [file-path]
                       (try
                         (let [result (outline-fn {:file file-path})]
                           (when-not (:error result)
                             (->> (:forms result)
                                  (filter :complexity)
                                  (map (fn [form]
                                         {:name          (str (:name form))
                                          :ns            (str (:ns result (:ns form)))
                                          :file          file-path
                                          :line          (:line form)
                                          :nesting-depth (get-in form [:complexity :nesting-depth])
                                          :let-bindings  (get-in form [:complexity :let-bindings])
                                          :cond-branches (get-in form [:complexity :cond-branches])})))))
                         (catch Exception e
                           (log/debug "Structural analysis failed for" file-path ":" (ex-message e))
                           nil))))
             vec)))
    (catch Exception e
      (log/debug "Structural data collection failed:" (ex-message e))
      [])))

(defn- collect-kondo-lint
  "Run kondo lint via requiring-resolve. Returns findings or []."
  [path]
  (try
    (when-let [handle (try-resolve 'clj-kondo-mcp.tools/handle-kondo)]
      (let [result (handle {:command "lint"
                            :path    path
                            :level   "warning"
                            :limit   50})]
        (when-let [text (get-in result [:content 0 :text])]
          (let [parsed (read-string text)]
            (or (:findings parsed) [])))))
    (catch Exception e
      (log/debug "Kondo lint collection failed:" (ex-message e))
      [])))

(defn- search-related-memory
  "Search memory for entries tagged with relevant namespaces.
   Returns {ns-str [{:id :type :preview}]}."
  [namespaces scope]
  (rescue {}
    (when-let [handle (try-resolve 'hive-mcp.tools.consolidated.memory/handle-memory)]
          (let [query-str (str "convention decision principle " (str/join " " (take 5 namespaces)))]
            (when-let [raw (handle {:command   "search"
                                    :query     query-str
                                    :directory (when scope (resolve-project-dir scope))
                                    :limit     10})]
              (when-let [text (:text raw)]
                (when-let [parse (try-resolve 'clojure.data.json/read-str)]
                  (let [results (:results (parse text :key-fn keyword))]
                    ;; Group by namespace match
                    (reduce (fn [acc entry]
                              (let [tags (set (:tags entry))
                                    matching-ns (filter (fn [ns-name]
                                                          (some #(str/includes? % ns-name) tags))
                                                        namespaces)]
                                (reduce (fn [acc2 ns-name]
                                          (update acc2 ns-name
                                                  (fnil conj [])
                                                  (select-keys entry [:id :type :preview])))
                                        acc
                                        matching-ns)))
                            {}
                            results)))))))))

(defn- aggregate-ns-stats
  "Aggregate per-namespace stats from var-defs. Pure."
  [var-defs]
  (->> var-defs
       (remove :private?)
       (group-by #(str (:ns %)))
       (mapv (fn [[ns-name vds]]
               {:ns        ns-name
                :var-count (count vds)}))))

;; =============================================================================
;; Main Handler
;; =============================================================================

(defn handle-audit
  "Run a comprehensive codebase health audit.

   Params:
     :scope      — project-id (default: from path or hive-mcp)
     :path       — directory to audit
     :namespace  — namespace prefix filter
     :budget     — character budget (default: 5000)
     :detectors  — comma-separated detector names (default: all)
     :project_root — explicit project root path"
  [{:keys [scope path namespace budget detectors project_root] :as _params}]
  (try
    (let [;; Parse detector set
          active (if (and detectors (string? detectors) (seq detectors))
                   (into #{} (map (comp keyword str/trim) (str/split detectors #",")))
                   #{:all})

          ;; Resolve project
          project-root (or project_root
                           path
                           (when scope (resolve-project-dir scope)))
          project-params (cond
                           project-root {:project-root project-root}
                           scope        {:project-id scope}
                           :else        {:project-id "hive-mcp"})

          ;; === COLLECT (IO) ===
          lsp-data (lsp-core/resolve-lsp-data project-params)]

      (if (:error lsp-data)
        ;; Graceful degradation: run what we can without LSP
        (let [kondo-findings (when (and path (run? active :lint))
                               (collect-kondo-lint path))
              all-findings   (if (seq kondo-findings)
                               (det/detect-lint-issues kondo-findings)
                               [])
              result         (pipeline/run-audit-pipeline
                              all-findings {} (or budget 5000)
                              (or namespace scope "project")
                              {:files "?" :functions "?" :namespaces "?"})]
          (text-result (assoc result :warning "LSP data unavailable — partial audit only")))

        ;; Full audit with LSP data
        (let [{:keys [var-defs call-graph ns-graph]} lsp-data

              ;; Filter by namespace if specified
              filtered-vds (if namespace
                             (filterv #(str/starts-with? (str (:ns %)) namespace) var-defs)
                             var-defs)

              ;; Pre-compute shared graph analysis (all pure)
              fm         (graph/compute-fan-metrics call-graph)
              classified (graph/classify-fan-metrics fm)
              purity     (graph/classify-purity call-graph var-defs)
              dead       (graph/detect-dead-code var-defs call-graph)
              cycles     (graph/detect-namespace-cycles ns-graph)
              cbase      (graph/codebase-map var-defs)
              ns-stats   (aggregate-ns-stats filtered-vds)

              ;; Structural complexity (IO: reads files)
              structural (when (run? active :complexity)
                           (collect-structural-data var-defs namespace))

              ;; Kondo lint (IO, best-effort)
              kondo      (when (and (run? active :lint) project-root)
                           (collect-kondo-lint project-root))

              ;; === DETECT (pure) ===
              all-findings
              (cond-> []
                (and (run? active :complexity) (seq structural))
                (into (det/detect-complexity structural))

                (run? active :big-files)
                (into (det/detect-big-files (:files cbase)))

                (run? active :fan)
                (into (det/detect-fan-anomalies classified))

                (run? active :dead-code)
                (into (det/detect-dead-code dead))

                (and (run? active :lint) (seq kondo))
                (into (det/detect-lint-issues kondo))

                (run? active :cycles)
                (into (det/detect-cycles cycles))

                (run? active :impurity)
                (into (det/detect-unmarked-impurity purity))

                (run? active :god-ns)
                (into (det/detect-god-namespaces ns-stats)))

              ;; Filter findings to namespace scope (graph detectors produce project-wide)
              all-findings (if namespace
                             (filterv (fn [f]
                                        (let [fns (get-in f [:location :ns])]
                                          (or (nil? fns)
                                              (str/starts-with? fns namespace))))
                                      all-findings)
                             all-findings)

              ;; === KG ENRICH (IO) ===
              finding-ns (distinct (keep #(get-in % [:location :ns]) all-findings))
              memory-hits (search-related-memory finding-ns scope)

              ;; === PIPELINE (pure) ===
              scope-desc (or namespace scope "project")
              stats      {:files      (count (:files cbase))
                          :functions  (count filtered-vds)
                          :namespaces (count ns-stats)}

              result (pipeline/run-audit-pipeline
                      all-findings memory-hits
                      (or budget 5000) scope-desc stats)]

          (text-result result))))

    (catch Exception e
      (log/error "Audit failed:" (ex-message e))
      {:type "text"
       :text (to-json {:error   "Audit failed"
                       :details (ex-message e)})})))

(m/=> handle-audit
      [:=> [:cat [:map [:scope {:optional true} [:maybe :string]]
                  [:path {:optional true} [:maybe :string]]
                  [:namespace {:optional true} [:maybe :string]]
                  [:budget {:optional true} [:maybe number?]]
                  [:detectors {:optional true} [:maybe :string]]
                  [:project_root {:optional true} [:maybe :string]]]]
       [:map [:type [:= "text"]] [:text :string]]])
