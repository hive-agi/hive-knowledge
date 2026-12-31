;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.enrichment.collectors.structural
  "ACL: rewrite-clj structural analysis → L1Facts fragment.

   Discovers files from seed paths, runs outline on each,
   assembles ns-graph from require declarations.

   IO boundary: reads files via structural.core (which calls slurp).
   Output: pure L1Facts data.

   Reuses: :sa/outline, :sa/ns, :sa/search via structural.core"
  (:require [hive-knowledge.enrichment.data :as data]
            [hive-dsl.result :as r]
            [taoensso.timbre :as log]
            [hive-shape.fs.source-exts :as ext]
            [malli.core :as m]))

;; =============================================================================
;; Requiring-Resolve Helpers
;; =============================================================================

(defn- resolve-api!
  "Resolve a symbol via requiring-resolve. Returns Result."
  [sym]
  (if-let [v (r/guard Exception nil (requiring-resolve sym))]
    (r/ok v)
    (r/err :ns/dependency-unavailable {:symbol sym})))

;; =============================================================================
;; File Discovery
;; =============================================================================

(defn- clj-file? [^java.io.File f]
  (and (.isFile f)
       (ext/tracked-source-ext? (.getName f))))

(defn- discover-files
  "Discover Clojure source files from seed paths.
   If paths are specific files, use them directly.
   If paths are directories, walk them.
   If no paths, returns empty."
  [paths file-limit]
  (let [files (mapcat
               (fn [path]
                 (let [f (java.io.File. ^String path)]
                   (cond
                     (and (.isFile f) (clj-file? f)) [f]
                     (.isDirectory f) (->> (file-seq f)
                                           (filter clj-file?))
                     :else [])))
               paths)]
    (->> files
         (distinct)
         (take file-limit)
         vec)))

;; =============================================================================
;; Outline Collection
;; =============================================================================

(defn- collect-outline
  "Run structural outline on a single file. Returns form maps or nil."
  [outline-fn file]
  (r/guard Exception nil
           (let [result (outline-fn {:file (str file)})]
             (when-not (:error result)
               (:forms result)))))

(defn- collect-ns-declaration
  "Extract ns declaration from a file. Returns {:ns-name :requires :imports} or nil."
  [ns-fn file]
  (r/guard Exception nil
           (let [result (ns-fn {:file (str file)})]
             (when-not (:error result)
               result))))

;; =============================================================================
;; Public API
;; =============================================================================

(defn collect-structural
  "Collect L1 structural facts from seed paths.

   Pipeline:
   1. Discover files from seed paths
   2. Run outline on each file (forms + complexity)
   3. Extract ns declarations → ns-graph
   4. Assemble L1Facts fragment

   Input:  Seed map
   Output: L1Facts or nil on total failure"
  [seed]
  (let [outline-fn (:ok (resolve-api! 'hive-shape.core/outline))
        ns-fn      (:ok (resolve-api! 'hive-shape.core/ns-declaration))
        file-limit (data/seed->file-limit seed)
        files      (discover-files (:paths seed) file-limit)]
    (if (empty? files)
      (do (log/debug "structural collector: no files found for paths" (:paths seed))
          (data/make-l1-facts {:forms [] :ns-graph {} :file-count 0}))
      (let [;; Collect outlines
            form-limit (data/seed->form-limit seed)
            all-forms  (when outline-fn
                         (->> files
                              (mapcat #(collect-outline outline-fn %))
                              (take form-limit)
                              vec))

            ;; Collect ns-graph
            ns-graph (when ns-fn
                       (->> files
                            (keep (fn [f]
                                    (when-let [ns-decl (collect-ns-declaration ns-fn f)]
                                      [(:ns-name ns-decl)
                                       (select-keys ns-decl [:requires :imports])])))
                            (into {})))]
        (log/debug "structural collector:" (count files) "files,"
                   (count (or all-forms [])) "forms,"
                   (count (or ns-graph {})) "ns entries")
        (data/make-l1-facts
         {:forms      (or all-forms [])
          :ns-graph   (or ns-graph {})
          :call-sites [] ; populated by references collector
          :file-count (count files)})))))

(m/=> collect-structural [:=> [:cat :any] data/L1Facts])
