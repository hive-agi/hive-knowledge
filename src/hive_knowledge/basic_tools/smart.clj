;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.basic-tools.smart
  "IO orchestration for intelligent code tools.

   Implements the :bt/* extension points registered via init.clj.
   Orchestrates across structural analysis, provenance, KG, and
   vector search to enrich basic file operations.

   IO Sandwich per function:
     Action:      read file / query vector index / query KG
     Calculation: format outline, merge-and-rank, parse predicates
     Action:      return formatted response

   Registry keys:
     :bt/smart-read   -> smart-read-file
     :bt/sem-glob     -> semantic-glob
     :bt/struct-grep  -> structural-grep
     :bt/code-search  -> code-search"
  (:require [hive-knowledge.basic-tools.format :as fmt]
            [hive-knowledge.basic-tools.compression :as compress]
            [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-shape.fs.source-exts :as ext]
            [clojure.java.shell]
            [malli.core :as m]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Resolution Helpers (lazy, no compile-time deps)
;; =============================================================================

(defn- resolve-scope-path
  "Resolve a scope (project-id) to its filesystem path via project tree.
   Fallback chain: explicit path > scope resolution > current directory > \".\""
  [path scope]
  (or path
      (when scope
        (rescue nil
          (when-let [query-fn (try-resolve 'hive-mcp.project.tree/query-project-by-id)]
                      (:project/path (query-fn scope)))))
      "."))

;; =============================================================================
;; smart-read-file (:bt/smart-read)
;; =============================================================================

(defn smart-read-file
  "Enriched file read: numbered content + outline + provenance + context.

   Input:  {:keys [path offset limit]}
   Output: formatted string with sections

   Sections:
   1. Normal numbered content (same as basic read)
   2. === Outline === from structural/core/outline
   3. === Provenance === from provenance/query (recent changes)
   4. === Context === from Chroma tag query file:<path> + edge traversal

   Registry key: :bt/smart-read"
  [{:keys [path offset limit compression max-lines]}]
  (let [offset (or offset 0)
        limit  (or limit 2000)
        ;; 1. Basic read (Action)
        content (rescue nil
                  (slurp path))]
    (if-not content
      (str "File not found: " path)
      (let [;; Compress before slicing (pure calculation)
            compressed (rescue content
                         (let [opts {:file-path path}]
                                                    (if compression
                                                      (compress/compress content (assoc opts
                                                                                        :level (keyword compression)
                                                                                        :max-lines max-lines))
                                                      (compress/auto-compress content (cond-> opts
                                                                                        max-lines (assoc :max-lines max-lines))))))
            lines (str/split-lines compressed)
            selected (->> lines (drop offset) (take limit))
            numbered (map-indexed
                      (fn [i line]
                        (format "%6d\u2192%s" (+ offset i 1) line))
                      selected)
            base-text (str/join "\n" numbered)

            ;; 2. Outline (Action + Calculation)
            outline-section
            (try
              (when-let [outline-fn (try-resolve 'hive-shape.core/outline)]
                (let [result (outline-fn {:file path})]
                  (when-not (:error result)
                    (fmt/format-outline-section result))))
              (catch Exception e
                (log/debug "Outline failed for" path ":" (.getMessage e))
                nil))

            ;; 3. Provenance (Action)
            provenance-section
            (try
              (when-let [query-fn (try-resolve 'hive-mcp.vectordb.facade/query-entries)]
                (let [entries (query-fn :tags [(str "file:" path) "provenance"] :limit 10)]
                  (when (seq entries)
                    (fmt/format-provenance-section
                     (mapv (fn [e]
                             {:id (:id e)
                              :content (:content e)
                              :date (some #(when (str/starts-with? % "date:")
                                             (subs % 5))
                                          (or (:tags e) []))
                              :file path})
                           entries)))))
              (catch Exception e
                (log/debug "Provenance query failed for" path ":" (.getMessage e))
                nil))

            ;; 4. Context (Action — KG edges related to this file)
            context-section
            (try
              (when-let [get-edges (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)]
                (let [edges (get-edges path)
                      node-ids (->> edges
                                    (map :kg-edge/to)
                                    (remove nil?)
                                    distinct
                                    (take 10))]
                  (when (seq node-ids)
                    (when-let [get-entry (try-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
                      (let [nodes (keep (fn [nid]
                                          (when-let [entry (get-entry nid)]
                                            (select-keys entry [:id :content :type :tags])))
                                        node-ids)]
                        (when (seq nodes)
                          (fmt/format-context-section nodes)))))))
              (catch Exception e
                (log/debug "Context query failed for" path ":" (.getMessage e))
                nil))

            ;; Assemble (Calculation)
            sections (cond-> [base-text]
                       outline-section    (conj (str "\n=== Outline ===\n" outline-section))
                       provenance-section (conj (str "\n=== Provenance ===\n" provenance-section))
                       context-section    (conj (str "\n=== Context ===\n" context-section)))]
        (str/join "\n" sections)))))

;; =============================================================================
;; Enrichment: grep results (:bt/enrich-grep)
;; =============================================================================

(defn parse-grep-file-paths
  "Extract unique file paths from ripgrep output (path:line:content format)."
  [output]
  (->> (str/split-lines (str output))
       (keep (fn [line]
               (when-not (str/blank? line)
                 (first (str/split line #":" 2)))))
       (filter (fn [p] (and (not (str/blank? p))
                            (str/includes? p "/"))))
       distinct
       vec))

(defn- enrich-file
  "Build enrichment context for a single file: outline brief + KG entries.
   Returns {:file str :brief str :kg-entries [...]} or nil on failure."
  [file-path]
  (rescue nil
    (let [;; Structural outline
              brief (try
                      (when-let [outline-fn (try-resolve 'hive-shape.core/outline)]
                        (let [result (outline-fn {:file file-path})]
                          (when-not (:error result)
                            (fmt/format-file-brief result))))
                      (catch Exception _ nil))
              ;; KG context
              kg-entries (try
                           (when-let [get-edges (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)]
                             (let [edges (get-edges file-path)
                                   node-ids (->> edges
                                                 (map :kg-edge/to)
                                                 (remove nil?)
                                                 distinct
                                                 (take 3))]
                               (when (seq node-ids)
                                 (when-let [get-entry (try-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
                                   (keep (fn [nid]
                                           (when-let [entry (get-entry nid)]
                                             (select-keys entry [:id :content :type :tags])))
                                         node-ids)))))
                           (catch Exception _ nil))]
          (when (or brief kg-entries)
            {:file       file-path
             :brief      brief
             :kg-entries (vec (or kg-entries []))}))))

(defn enrich-grep-results
  "Enrich basic ripgrep output with structural + KG context for top files.

   Input:  {:basic-output str :pattern str :file-paths [str]}
   Output: enriched string (basic output + === File Context === section)

   Pure function — all IO via try-resolve. If enrichment fails, returns
   basic output unchanged."
  [{:keys [basic-output file-paths]}]
  (rescue basic-output
    (let [top-files  (take 5 file-paths)
              contexts   (keep enrich-file top-files)
              enrichment (when (seq contexts)
                           (fmt/format-grep-enrichment contexts))]
          (if enrichment
            (str basic-output "\n\n" enrichment)
            basic-output))))

;; =============================================================================
;; Enrichment: glob results (:bt/enrich-glob)
;; =============================================================================

(defn enrich-glob-results
  "Enrich basic glob output with structural metadata + KG context.

   Input:  {:basic-output str :file-paths [str]}
   Output: enriched string (basic output + === File Metadata === section)

   Pure function — all IO via try-resolve. If enrichment fails, returns
   basic output unchanged."
  [{:keys [basic-output file-paths]}]
  (rescue basic-output
    (let [;; Only enrich Clojure files (outline works on .clj/.cljs/.cljc)
              clj-files  (->> file-paths
                              (filter ext/tracked-source-ext?)
                              (take 10))
              contexts   (keep enrich-file clj-files)
              enrichment (when (seq contexts)
                           (fmt/format-glob-enrichment contexts))]
          (if enrichment
            (str basic-output "\n\n" enrichment)
            basic-output))))

;; =============================================================================
;; semantic-glob (:bt/sem-glob)
;; =============================================================================

(defn semantic-glob
  "Vector search for files matching a natural language query.

   Input:  {:keys [query path limit]}
   Output: newline-joined file paths (same format as basic glob)

   Pipeline:
   1. code-index/search-code with query
   2. Map results to file paths (resolve ns/name -> file via metadata)
   3. Filter by path prefix if given

   Registry key: :bt/sem-glob"
  [{:keys [query path limit]}]
  (let [limit (or limit 20)]
    (try
      (when-let [search-fn (try-resolve 'hive-knowledge.vector.code-index/search-code)]
        (let [results (search-fn query (* 2 limit))
              ;; Extract file paths from results
              file-paths (->> results
                              (keep (fn [{:keys [id meta]}]
                                      (or (:file-path meta)
                                          (:file meta)
                                          ;; ID might be "file:/path/to/file.clj"
                                          (when (str/starts-with? (str id) "file:")
                                            (subs (str id) 5)))))
                              distinct
                              ;; Filter by path prefix if given
                              (filter (fn [fp]
                                        (if path
                                          (str/starts-with? fp (str path))
                                          true)))
                              (take limit))]
          (if (seq file-paths)
            (str/join "\n" file-paths)
            "No matches found")))
      (catch Exception e
        (log/debug "Semantic glob failed:" (.getMessage e))
        "No matches found"))))

;; =============================================================================
;; structural-grep (:bt/struct-grep)
;; =============================================================================

(defn structural-grep
  "Structural form search using rewrite-clj predicates.

   Input:  {:keys [name-pattern path include form_type min_arity
                   min_nesting has_docstring private]}
   Output: file:line:name format (same format as ripgrep)

   Pipeline:
   1. Discover .clj files in path via babashka.fs/glob
   2. Build pred-map from params
   3. Call structural/core/search-forms per file
   4. Format as file:line:name

   Registry key: :bt/struct-grep"
  [{:keys [name-pattern path include form_type min_arity
           min_nesting has_docstring private]}]
  (try
    (let [search-fn  (requiring-resolve 'hive-shape.core/search-forms)
          root       (or path ".")
          _pattern    (or include "*.clj")
          files      (->> (file-seq (java.io.File. root))
                          (filter #(and (.isFile %)
                                        (ext/tracked-source-ext? (.getName %))))
                          (take 500))
          ;; Build pred-map from params
          pred-map   (cond-> {}
                       form_type     (assoc :type (keyword form_type))
                       min_arity     (assoc :min-arity min_arity)
                       min_nesting   (assoc :min-nesting min_nesting)
                       has_docstring (assoc :has-docstring? has_docstring)
                       private       (assoc :private? private)
                       name-pattern  (assoc :name-pattern name-pattern))
          results    (mapcat
                      (fn [f]
                        (rescue nil
                          (let [fp (.getAbsolutePath f)
                                                          matches (search-fn {:file fp :pred-map pred-map})]
                                                      (when (and (sequential? matches) (seq matches))
                                                        (map (fn [m]
                                                               (str fp ":" (:line m 0) ":" (:name m "?")))
                                                             matches)))))
                      files)]
      (if (seq results)
        (str/join "\n" (take 200 results))
        "No matches found"))
    (catch Exception e
      (log/debug "Structural grep failed:" (.getMessage e))
      "No matches found")))

;; =============================================================================
;; code-search (:bt/code-search)
;; =============================================================================

(defn- looks-like-symbol?
  "Heuristic: does the query look like a Clojure symbol reference?"
  [query]
  (boolean (re-matches #"[a-zA-Z_\-][a-zA-Z0-9_\-\./*]*" query)))

(defn- has-structural-keywords?
  "Heuristic: does the query mention structural patterns?"
  [query]
  (let [q (str/lower-case query)]
    (boolean (some #(str/includes? q %)
                   ["complex" "nesting" "multi-arity" "deep" "arity"
                    "defprotocol" "defrecord" "defmulti" "private"
                    "docstring" "undocumented"]))))

(defn code-search
  "Unified code search pipeline across multiple sources.

   Input:  {:keys [query scope path namespace type limit]}
           type: 'all' (default), 'text', 'structural', 'semantic', 'symbol'
   Output: formatted ranked results string

   Pipeline:
   1. Vector seeds from code-index/search-code (semantic)
   2. Symbol resolution via kondo/LSP var-defs (if query looks like symbol)
   3. Structural search if query has structural keywords
   4. Text grep fallback
   5. KG context via subgraph/extract-subgraph (spreading activation)
   6. format/merge-and-rank -> deduplicate, score, format

   Registry key: :bt/code-search"
  [{:keys [query scope path type limit]}]
  (let [limit    (or limit 20)
        type     (or type "all")
        root     (resolve-scope-path path scope)
        sources  (atom {})

        ;; 1. Semantic search (unless type restricts it)
        _ (when (#{"all" "semantic"} type)
            (try
              (when-let [search-fn (try-resolve 'hive-knowledge.vector.code-index/search-code)]
                (let [results (search-fn query (* 2 limit))]
                  (when (seq results)
                    (swap! sources assoc :semantic
                           (mapv (fn [{:keys [id score meta]}]
                                   {:id id :score score
                                    :file (or (:file meta) (:file-path meta))
                                    :line (:line meta)
                                    :preview (str (or (:fn-name meta) id))})
                                 results)))))
              (catch Exception e
                (log/debug "Semantic search failed:" (.getMessage e)))))

        ;; 2. Symbol resolution (if query looks like a symbol)
        _ (when (and (#{"all" "symbol"} type) (looks-like-symbol? query))
            (try
              (when-let [find-var (try-resolve 'hive-knowledge.lsp-inference.tools/find-var)]
                (let [results (find-var {:var-name query :path root})]
                  (when (and (map? results) (not (:error results)))
                    (swap! sources assoc :symbol
                           [{:id query :score 1.0
                             :file (:file results)
                             :line (:line results)
                             :preview (str (:ns results) "/" (:name results))}]))))
              (catch Exception e
                (log/debug "Symbol resolution failed:" (.getMessage e)))))

        ;; 3. Structural search (if query has structural keywords)
        _ (when (and (#{"all" "structural"} type) (has-structural-keywords? query))
            (try
              (let [pred-map (cond-> {}
                               (str/includes? (str/lower-case query) "complex")
                               (assoc :min-nesting 4)
                               (str/includes? (str/lower-case query) "multi-arity")
                               (assoc :multi-arity? true)
                               (str/includes? (str/lower-case query) "undocumented")
                               (assoc :has-docstring? false)
                               (str/includes? (str/lower-case query) "private")
                               (assoc :private? true))
                    result (structural-grep {:path root :form_type "defn"
                                             :min_nesting (:min-nesting pred-map)
                                             :has_docstring (:has-docstring? pred-map)
                                             :private (:private? pred-map)})]
                (when (and result (not= result "No matches found"))
                  (let [lines (str/split-lines result)]
                    (swap! sources assoc :structural
                           (mapv (fn [line]
                                   (let [parts (str/split line #":" 3)]
                                     {:id (or (get parts 2) line)
                                      :score 0.7
                                      :file (get parts 0)
                                      :line (rescue 0
                                              (Integer/parseInt (get parts 1 "0")))
                                      :preview line}))
                                 (take limit lines))))))
              (catch Exception e
                (log/debug "Structural search failed:" (.getMessage e)))))

        ;; 4. Text grep fallback
        _ (when (#{"all" "text"} type)
            (try
              (let [;; Multi-word queries become OR patterns for rg
                    rg-pattern (let [words (str/split (str/trim query) #"\s+")]
                                 (if (> (count words) 1)
                                   (str/join "|" words)
                                   query))
                    result (clojure.java.shell/sh
                            "rg" "--line-number" "--no-heading"
                            "--glob" "*.{clj,cljs,cljc}" rg-pattern root)]
                (when (and (zero? (:exit result)) (seq (:out result)))
                  (let [lines (take limit (str/split-lines (:out result)))]
                    (swap! sources assoc :text
                           (mapv (fn [line]
                                   (let [parts (str/split line #":" 3)]
                                     {:id (str (get parts 0) ":" (get parts 1))
                                      :score 0.5
                                      :file (get parts 0)
                                      :line (rescue 0
                                              (Integer/parseInt (get parts 1 "0")))
                                      :preview (str/trim (or (get parts 2) line))}))
                                 lines)))))
              (catch Exception e
                (log/debug "Text grep failed:" (.getMessage e)))))

        ;; 5. KG context (spreading activation)
        _ (when (#{"all" "semantic"} type)
            (try
              (when-let [extract-fn (try-resolve 'hive-knowledge.graph.subgraph/extract-subgraph)]
                (let [result (extract-fn {:query query :scope scope :max-nodes 10})]
                  (when (and (map? result) (seq (:nodes result)))
                    (swap! sources assoc :kg
                           (mapv (fn [node]
                                   {:id (:id node)
                                    :score (or (:activation node) 0.3)
                                    :preview (when-let [c (:content node)]
                                               (subs (str c) 0 (min 80 (count (str c)))))})
                                 (:nodes result))))))
              (catch Exception e
                (log/debug "KG context failed:" (.getMessage e)))))

        ;; 6. Merge, rank, format (Calculation)
        merged (fmt/merge-and-rank @sources limit)]
    (fmt/format-code-search-results merged)))

(m/=> smart-read-file
      [:=> [:cat [:map [:path {:optional true} [:maybe :string]]
                  [:offset {:optional true} [:maybe :int]]
                  [:limit {:optional true} [:maybe :int]]
                  [:compression {:optional true} [:maybe [:or :string :keyword]]]
                  [:max-lines {:optional true} [:maybe :int]]]]
       :string])

(m/=> parse-grep-file-paths [:=> [:cat :any] [:vector :string]])

(def ^:private EnrichInput
  [:map [:basic-output :string]
   [:pattern {:optional true} :any]
   [:file-paths {:optional true} [:maybe [:sequential :string]]]])

(m/=> enrich-grep-results [:=> [:cat EnrichInput] :string])

(m/=> enrich-glob-results [:=> [:cat EnrichInput] :string])

(m/=> semantic-glob
      [:=> [:cat [:map [:query {:optional true} :any]
                  [:path {:optional true} [:maybe :string]]
                  [:limit {:optional true} [:maybe :int]]]]
       [:maybe :string]])

(m/=> structural-grep [:=> [:cat [:maybe :map]] :string])

(m/=> code-search
      [:=> [:cat [:map [:query :string]
                  [:scope {:optional true} [:maybe :string]]
                  [:path {:optional true} [:maybe :string]]
                  [:type {:optional true} [:maybe [:enum "all" "text" "structural" "semantic" "symbol"]]]
                  [:limit {:optional true} [:maybe :int]]]]
       :string])
