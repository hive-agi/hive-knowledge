;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
;; This file is part of hive-knowledge.
;; Copyright (c) 2026 Pedro Gomes Branquinho (BuddhiLW)

(ns hive-knowledge.provenance.query
  "Provenance query layer — traverse provenance edges to answer
   'why did this change?' and 'what did this decision affect?'

   Registry keys: :fp/why-fn, :fp/impact, :fp/ns-evo,
                  :fp/branch-history, :fp/ling-contributions.
   DDD: Query/Read model — no side effects."
  (:require [clojure.string :as str]
            [taoensso.timbre :as log]
            [hive-dsl.result :refer [rescue]]
            [hive-dsl.resolve :refer [try-resolve]]))

;; =============================================================================
;; Internal Helpers
;; =============================================================================

(defn- query-entries-by-tags
  "Query Chroma entries matching ALL given tags.

   Returns seq of entry maps or []."
  [tags & {:keys [limit] :or {limit 50}}]
  (try
    (when-let [query-fn (try-resolve 'hive-mcp.vectordb.facade/query-entries)]
      (or (query-fn :tags tags :limit limit) []))
    (catch Exception e
      (log/debug "query-entries-by-tags failed:" (.getMessage e))
      [])))

(defn- get-edges-from
  "Get outgoing edges from a node. Returns seq of edge maps or []."
  [node-id]
  (rescue []
    (when-let [f (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-from)]
          (or (f node-id) []))))

(defn- get-edges-to
  "Get incoming edges to a node. Returns seq of edge maps or []."
  [node-id]
  (rescue []
    (when-let [f (try-resolve 'hive-mcp.knowledge-graph.edges/get-edges-to)]
          (or (f node-id) []))))

(defn- get-entry
  "Get a single Chroma entry by ID. Returns map or nil."
  [entry-id]
  (rescue nil
    (when-let [f (try-resolve 'hive-mcp.vectordb.facade/get-entry-by-id)]
          (f entry-id))))

(defn- entry-mentions-fn?
  "Check if an entry's content mentions a function name."
  [entry fn-name]
  (when-let [content (:content entry)]
    (let [content-str (if (string? content) content (str content))]
      (str/includes? content-str (str "`" fn-name "`")))))

(defn- extract-file-info
  "Extract file path and function info from a provenance entry's tags."
  [entry]
  (let [tags (or (:tags entry) [])
        tag-list (if (string? tags) (str/split tags #",") tags)]
    {:file (some #(when (str/starts-with? % "file:") (subs % 5)) tag-list)
     :ns   (some #(when (str/starts-with? % "ns:") (subs % 3)) tag-list)
     :date (some #(when (str/starts-with? % "date:") (subs % 5)) tag-list)}))

;; =============================================================================
;; Public Query API
;; =============================================================================

(defn why-did-fn-change
  "Trace why a function changed: find provenance notes mentioning the function,
   then traverse :derived-from edges to find the decisions that motivated it.

   Input:  {:keys [fn-name file-path limit] :or {limit 20}}
   Output: {:provenance-entries [{:id :content :date :file}]
            :decisions [{:id :content :relation}]
            :fn-name str
            :file-path str}

   Registry key: :fp/why-fn"
  [{:keys [fn-name file-path limit] :or {limit 20}}]
  (let [;; Query provenance entries by file tag if provided, else by provenance tag
        base-tags (cond-> ["provenance"]
                    file-path (conj (str "file:" file-path)))
        prov-entries (query-entries-by-tags base-tags :limit limit)
        ;; Filter to entries that mention the function name
        matching (if fn-name
                   (filterv #(entry-mentions-fn? % fn-name) prov-entries)
                   prov-entries)
        ;; For each matching entry, traverse :derived-from edges to find decisions
        decisions
        (into []
              (comp
               (mapcat (fn [entry]
                         (let [edges (get-edges-from (:id entry))]
                           (->> edges
                                (filter #(= :derived-from (:kg-edge/relation %)))
                                (keep (fn [edge]
                                        (when-let [target (get-entry (:kg-edge/to edge))]
                                          {:id (:id target)
                                           :content (:content target)
                                           :type (:type target)
                                           :relation :derived-from
                                           :provenance-entry-id (:id entry)})))))))
               (distinct))
              matching)]
    {:provenance-entries (mapv (fn [e]
                                 (merge {:id (:id e) :content (:content e)}
                                        (extract-file-info e)))
                               matching)
     :decisions decisions
     :fn-name fn-name
     :file-path file-path}))

(defn what-did-decision-affect
  "Find what files/functions a decision affected: find incoming :derived-from
   edges to the decision, then extract file/fn info from provenance notes.

   Input:  {:keys [decision-id limit] :or {limit 50}}
   Output: {:decision-id str
            :affected-files [{:file :ns :date :entry-id :content-preview}]
            :total n}

   Registry key: :fp/impact"
  [{:keys [decision-id limit] :or {limit 50}}]
  (let [;; Find edges pointing TO this decision with :derived-from relation
        incoming (get-edges-to decision-id)
        derived-edges (filterv #(= :derived-from (:kg-edge/relation %)) incoming)
        ;; Look up the provenance entry (the :from side of each edge)
        affected (into []
                       (comp
                        (keep (fn [edge]
                                (when-let [entry (get-entry (:kg-edge/from edge))]
                                  (let [info (extract-file-info entry)]
                                    {:file (:file info)
                                     :ns (:ns info)
                                     :date (:date info)
                                     :entry-id (:id entry)
                                     :content-preview (when-let [c (:content entry)]
                                                        (let [s (if (string? c) c (str c))]
                                                          (subs s 0 (min 200 (count s)))))}))))
                        (take limit))
                       derived-edges)]
    {:decision-id decision-id
     :affected-files affected
     :total (count affected)}))

(defn evolution-of-ns
  "Show the evolution timeline of a namespace: find provenance notes tagged
   with the namespace, ordered by date.

   Input:  {:keys [ns-name limit] :or {limit 30}}
   Output: {:ns-name str
            :timeline [{:date :summary :file :entry-id}]
            :total n}

   Registry key: :fp/ns-evo"
  [{:keys [ns-name limit] :or {limit 30}}]
  (let [tags ["provenance" (str "ns:" ns-name)]
        entries (query-entries-by-tags tags :limit limit)
        timeline (->> entries
                      (mapv (fn [e]
                              (let [info (extract-file-info e)]
                                {:date (:date info)
                                 :file (:file info)
                                 :entry-id (:id e)
                                 :summary (when-let [c (:content e)]
                                            (let [s (if (string? c) c (str c))
                                                  lines (str/split-lines s)]
                                              ;; Extract summary line
                                              (some #(when (str/starts-with? % "**Summary:**")
                                                       (str/trim (subs % 12)))
                                                    lines)))})))
                      (sort-by :date))]
    {:ns-name ns-name
     :timeline timeline
     :total (count timeline)}))

;; =============================================================================
;; Branch-Aware Provenance Queries
;; =============================================================================

(defn branch-history
  "Query provenance filtered by branch tag.
   Returns timeline of changes made on a specific KG branch.

   Input:  {:keys [branch-name limit] :or {limit 50}}
   Output: {:branch-name str
            :entries [{:id :content-preview :date :file :ling-id}]
            :total n}

   Registry key: :fp/branch-history"
  [{:keys [branch-name limit] :or {limit 50}}]
  (let [tags ["provenance" (str "branch:" (if (keyword? branch-name)
                                            (name branch-name)
                                            (str branch-name)))]
        entries (query-entries-by-tags tags :limit limit)]
    {:branch-name (if (keyword? branch-name) (name branch-name) (str branch-name))
     :entries (mapv (fn [e]
                      (let [info (extract-file-info e)
                            tag-list (or (:tags e) [])
                            tags-seq (if (string? tag-list) (str/split tag-list #",") tag-list)]
                        {:id (:id e)
                         :content-preview (when-let [c (:content e)]
                                            (let [s (if (string? c) c (str c))]
                                              (subs s 0 (min 200 (count s)))))
                         :date (:date info)
                         :file (:file info)
                         :ling-id (some #(when (str/starts-with? % "ling:")
                                           (subs % 5))
                                        tags-seq)}))
                    entries)
     :total (count entries)}))

(defn ling-contributions
  "Query what a specific ling contributed: provenance entries tagged with ling:<id>.

   Input:  {:keys [ling-id limit] :or {limit 50}}
   Output: {:ling-id str
            :contributions [{:id :content-preview :date :file :branch}]
            :total n}

   Registry key: :fp/ling-contributions"
  [{:keys [ling-id limit] :or {limit 50}}]
  (let [tags ["provenance" (str "ling:" ling-id)]
        entries (query-entries-by-tags tags :limit limit)]
    {:ling-id ling-id
     :contributions (mapv (fn [e]
                            (let [info (extract-file-info e)
                                  tag-list (or (:tags e) [])
                                  tags-seq (if (string? tag-list) (str/split tag-list #",") tag-list)]
                              {:id (:id e)
                               :content-preview (when-let [c (:content e)]
                                                  (let [s (if (string? c) c (str c))]
                                                    (subs s 0 (min 200 (count s)))))
                               :date (:date info)
                               :file (:file info)
                               :branch (some #(when (str/starts-with? % "branch:")
                                                (subs % 7))
                                             tags-seq)}))
                          entries)
     :total (count entries)}))
