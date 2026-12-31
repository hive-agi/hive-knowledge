;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.lsp-inference.tools.structural
  "L1.5 structural analysis handlers — outline / extract / search-forms.

   Wraps hive-shape.core (rewrite-clj) for whitespace-
   preserving form extraction + complexity-aware structural search.
   Falls back to the LSP var-defs index when callers pass a namespace
   or symbol instead of a concrete file path."
  (:require [hive-knowledge.lsp-inference.core :as lsp-core]
            [hive-knowledge.lsp-inference.tools.kg-layer :as kg]
            [hive-dsl.result :refer [rescue]]
            [malli.core :as m]))

(defn- resolve-structural-core
  "Resolve structural.core functions via requiring-resolve. Returns fn or nil."
  [fn-name]
  (kg/try-resolve (symbol "hive-shape.core" fn-name)))

(defn handle-outline
  "Structural outline of a file or namespace.
   L1.5: rewrite-clj structural analysis — all top-level forms with type,
   name, arities, docstrings, and complexity metrics."
  [{:keys [file namespace scope]}]
  (let [file-path (or file
                      ;; Resolve namespace to file via L1
                      (when namespace
                        (let [lsp-data (lsp-core/resolve-lsp-data
                                        {:project-id (or scope "hive-mcp")})]
                          (when-not (:error lsp-data)
                            (some->> (:var-defs lsp-data)
                                     (filter #(= (str (:ns %)) (str namespace)))
                                     first
                                     :file
                                     kg/file-uri->path)))))]
    (if file-path
      (if-let [outline-fn (resolve-structural-core "outline")]
        (let [result (outline-fn {:file file-path})]
          (if (:error result)
            (kg/error-result (:error result))
            (kg/text-result result)))
        (kg/error-result "Structural analysis not available (rewrite-clj not loaded)"))
      (kg/error-result "Provide 'file' path or 'namespace' name"))))

(defn handle-extract
  "Extract a specific form body by name or line number.
   L1.5: whitespace-preserved form extraction."
  [{:keys [file name line scope]}]
  (let [file-path (or file
                      (when (and name scope)
                        ;; Try resolving symbol to file via L1
                        (let [lsp-data (lsp-core/resolve-lsp-data
                                        {:project-id (or scope "hive-mcp")})
                              [ns-filter sym-name] (kg/parse-qualified-name name)
                              vd (when-not (:error lsp-data)
                                   (kg/find-var-def (:var-defs lsp-data)
                                                    sym-name ns-filter))]
                          (when vd (kg/file-uri->path (str (:file vd)))))))]
    (if file-path
      (if-let [extract-fn (resolve-structural-core "extract-form")]
        (let [params (cond-> {:file file-path}
                       name (assoc :name (str name))
                       line (assoc :line line))
              result (extract-fn params)]
          (if (:error result)
            (kg/error-result (:error result))
            (kg/text-result result)))
        (kg/error-result "Structural analysis not available (rewrite-clj not loaded)"))
      (kg/error-result "Provide 'file' path, or 'name' + 'scope' to resolve"))))

(defn handle-search-forms
  "Find forms matching structural criteria across a scope.
   L1.5: pattern search over file structure."
  [{:keys [file scope form-type min-arity min-nesting
           multi-arity has-docstring private name-pattern]}]
  (let [pred-map (cond-> {}
                   form-type             (assoc :type (keyword form-type))
                   min-arity             (assoc :min-arity min-arity)
                   min-nesting           (assoc :min-nesting min-nesting)
                   (some? multi-arity)   (assoc :multi-arity? multi-arity)
                   (some? has-docstring) (assoc :has-docstring? has-docstring)
                   (some? private)       (assoc :private? private)
                   name-pattern          (assoc :name-pattern name-pattern))]
    (if file
      ;; Single file search
      (if-let [search-fn (resolve-structural-core "search-forms")]
        (let [result (search-fn {:file file :pred-map pred-map})]
          (if (:error result)
            (kg/error-result (:error result))
            (kg/text-result {:file file :matches result :count (count result)})))
        (kg/error-result "Structural analysis not available (rewrite-clj not loaded)"))
      ;; Scope-based search: resolve files from LSP data
      (let [lsp-data (lsp-core/resolve-lsp-data {:project-id (or scope "hive-mcp")})]
        (if (:error lsp-data)
          (kg/error-result (:error lsp-data))
          (if-let [search-fn (resolve-structural-core "search-forms")]
            (let [;; Get unique file paths from var-defs
                  files (->> (:var-defs lsp-data)
                             (map #(kg/file-uri->path (str (:file %))))
                             distinct
                             (take 50))  ;; Cap to avoid scanning entire codebase
                  results (->> files
                               (keep (fn [f]
                                       (rescue nil
                                         (let [matches (search-fn {:file f :pred-map pred-map})]
                                                                                    (when (and (seq matches) (not (:error matches)))
                                                                                      {:file f :matches matches})))))
                               vec)]
              (kg/text-result {:scope          scope
                               :files-searched (count files)
                               :results        results
                               :total-matches  (reduce + (map #(count (:matches %)) results))}))
            (kg/error-result "Structural analysis not available (rewrite-clj not loaded)")))))))

;; =============================================================================
;; Contracts
;; =============================================================================

;; Structural handlers take the MCP params map and always answer the MCP
;; envelope (kg/text-result or kg/error-result).
(m/=> handle-outline      [:=> [:cat [:map-of :keyword :any]] :map])
(m/=> handle-extract      [:=> [:cat [:map-of :keyword :any]] :map])
(m/=> handle-search-forms [:=> [:cat [:map-of :keyword :any]] :map])
